#include "lyra/lowering/mir_to_lir/function_lowerer.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/member_ref.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/lir/place_query.hpp"
#include "lyra/lir/referent.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/lowering/mir_to_lir/cleanups.hpp"
#include "lyra/lowering/mir_to_lir/unit_lowerer.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/object_operand.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::lowering::mir_to_lir {

namespace {

// A place is asked of `form`, which only a value is, and MIR states which of
// the two each expression is.
[[noreturn]] void NamesNoPlace(std::string_view form) {
  throw InternalError(
      std::format(
          "mir_to_lir: a place is asked of {}, which names none", form));
}

// The position a call names, where the part it names is a component of a
// product. Only a reference to a property names a property, and that is
// lowered as a step on its object before any entry is called, so one reaching
// here is a producer that named the wrong kind of part; a member still owing
// its check of the tag is one a legalized unit has stated.
auto ComponentPartOf(const mir::Direct& direct)
    -> std::optional<base::ComponentIndex> {
  return direct.part.transform([](const mir::CallPart& part) {
    return std::visit(
        Overloaded{
            [](base::ComponentIndex position) { return position; },
            [](const mir::ClassFieldTarget&) -> base::ComponentIndex {
              throw InternalError(
                  "mir_to_lir: an entry naming a property is a reference to "
                  "it, taken as a step on its object -- please report this as "
                  "a bug");
            },
            [](const mir::TagCheckedMemberTarget&) -> base::ComponentIndex {
              throw InternalError(
                  "mir_to_lir: a member of a tagged union still owes its check "
                  "of the tag, which a legalized unit has stated -- please "
                  "report this as a bug");
            }},
        part);
  });
}

// The place a place local names: its own storage, with nothing projected off
// it.
auto LocalPlace(lir::LocalId local) -> lir::Place {
  return lir::Place{.base = lir::Use{.value = local}, .chain = {}};
}

// The operators the executable IR realizes directly, which is every operator a
// MIR node carries: one a library performs is lifted to a call where the node
// would have been built, so none reaches here.
auto TranslateBinaryOp(mir::BinaryOp op) -> lir::BinaryOp {
  switch (op) {
    case mir::BinaryOp::kAdd:
      return lir::BinaryOp::kAdd;
    case mir::BinaryOp::kSub:
      return lir::BinaryOp::kSub;
    case mir::BinaryOp::kMul:
      return lir::BinaryOp::kMul;
    case mir::BinaryOp::kDiv:
      return lir::BinaryOp::kDiv;
    case mir::BinaryOp::kMod:
      return lir::BinaryOp::kMod;
    case mir::BinaryOp::kBitwiseAnd:
      return lir::BinaryOp::kBitwiseAnd;
    case mir::BinaryOp::kBitwiseOr:
      return lir::BinaryOp::kBitwiseOr;
    case mir::BinaryOp::kBitwiseXor:
      return lir::BinaryOp::kBitwiseXor;
    case mir::BinaryOp::kEquality:
      return lir::BinaryOp::kEquality;
    case mir::BinaryOp::kInequality:
      return lir::BinaryOp::kInequality;
    case mir::BinaryOp::kLessThan:
      return lir::BinaryOp::kLessThan;
    case mir::BinaryOp::kLessEqual:
      return lir::BinaryOp::kLessEqual;
    case mir::BinaryOp::kGreaterThan:
      return lir::BinaryOp::kGreaterThan;
    case mir::BinaryOp::kGreaterEqual:
      return lir::BinaryOp::kGreaterEqual;
    case mir::BinaryOp::kLogicalAnd:
      return lir::BinaryOp::kLogicalAnd;
    case mir::BinaryOp::kLogicalOr:
      return lir::BinaryOp::kLogicalOr;
    case mir::BinaryOp::kShl:
      return lir::BinaryOp::kShl;
    case mir::BinaryOp::kShr:
      return lir::BinaryOp::kShr;
  }
  throw InternalError("TranslateBinaryOp: unknown MIR BinaryOp");
}

auto TranslateUnaryOp(mir::UnaryOp op) -> lir::UnaryOp {
  switch (op) {
    case mir::UnaryOp::kMinus:
      return lir::UnaryOp::kMinus;
    case mir::UnaryOp::kBitwiseNot:
      return lir::UnaryOp::kBitwiseNot;
    case mir::UnaryOp::kLogicalNot:
      return lir::UnaryOp::kLogicalNot;
  }
  throw InternalError("TranslateUnaryOp: unknown MIR UnaryOp");
}

// What a dump of this function shows beside one of its locals. A local the
// source declared shows the identifier the design wrote; one the lowering added
// shows nothing, and the local's own number is what a reader has. It is a
// label: nothing resolves a name to a local at this layer, and no symbol is
// composed from it.
auto LocalLabel(const mir::CallableCode& code, mir::LocalId local)
    -> std::string {
  const std::optional<std::string_view> name =
      mir::NameOf(code.named_locals, local);
  return name.has_value() ? std::string{*name} : std::string{};
}

}  // namespace

auto FunctionLowerer::LowerCallTarget(
    const mir::Block& block, const mir::Callee& callee)
    -> diag::Result<lir::CallTarget> {
  return std::visit(
      Overloaded{
          [&](const mir::Direct& d) -> diag::Result<lir::CallTarget> {
            return std::visit(
                Overloaded{
                    [&](const mir::CallableTarget& t)
                        -> diag::Result<lir::CallTarget> {
                      return unit_->CallTargetOf(t.callable);
                    },
                    [&](const support::BuiltinFn& fn)
                        -> diag::Result<lir::CallTarget> {
                      std::vector<lir::TypeId> type_arguments;
                      type_arguments.reserve(d.type_arguments.size());
                      for (const mir::TypeId type : d.type_arguments) {
                        type_arguments.push_back(unit_->TranslateType(type));
                      }
                      return lir::CallTarget{lir::BuiltinTarget{
                          .fn = fn,
                          .position = ComponentPartOf(d),
                          .type_arguments = std::move(type_arguments)}};
                    },
                    // A body this unit states for the type, which no other
                    // unit names.
                    [&](const mir::TypeOperationTarget& t)
                        -> diag::Result<lir::CallTarget> {
                      return lir::CallTarget{lir::FunctionTarget{
                          .function = unit_->TypeOperationFunction(t)}};
                    },
                    [&](const mir::ExternalBringUpTarget& t)
                        -> diag::Result<lir::CallTarget> {
                      // It answers to no name, so its symbol is composed from
                      // the unit and which of them it is -- the same parts the
                      // unit that defines it composes.
                      return lir::CallTarget{lir::SymbolTarget{
                          .symbol = BringUpEntrySymbol(t.unit_name, t.entry)}};
                    }},
                d.target);
          },
          [](const mir::Construct&) -> diag::Result<lir::CallTarget> {
            return lir::CallTarget{lir::ConstructTarget{}};
          },
          [&](const mir::Indirect& i) -> diag::Result<lir::CallTarget> {
            auto code = LowerExpr(block, i.code);
            if (!code) {
              return std::unexpected(std::move(code.error()));
            }
            return lir::CallTarget{
                lir::IndirectTarget{.callee = *std::move(code)}};
          },
          // Which body runs is the receiving value's to decide, so what the
          // call states is where to look rather than what to call. The behavior
          // the layer above names becomes a coordinate here -- the declaration
          // that introduced it, and which of that declaration's introductions
          // it is (LRM 8.20) -- and where that lands in a value is settled with
          // the whole lineage in hand, which is nowhere near this pass. A
          // behavior an interface introduced is found instead among the
          // tables of the interfaces the object's class implements (LRM
          // 8.26.5), as Swift's `witness_method` stands beside its
          // `class_method`. The receiver is already the call's first argument,
          // as it is for a method named outright.
          [&](const mir::Virtual& v) -> diag::Result<lir::CallTarget> {
            if (unit_->Mir()
                    .GetClass(
                        mir::DeclaringClassOf(
                            unit_->Mir(), v.slot.introduced_by))
                    .is_interface) {
              return lir::CallTarget{lir::InterfaceDispatchTarget{
                  .requirement = unit_->SlotRef(v.slot)}};
            }
            return lir::CallTarget{
                lir::DispatchTarget{.method = unit_->SlotRef(v.slot)}};
          }},
      callee);
}

FunctionLowerer::FunctionLowerer(
    UnitLowerer& unit, const mir::CallableCode& code)
    : unit_(&unit),
      code_(&code),
      closure_(nullptr),
      span_(code.span),
      locals_(code.locals.size(), std::nullopt) {
}

FunctionLowerer::FunctionLowerer(UnitLowerer& unit, mir::ClosureId closure)
    : unit_(&unit),
      code_(&unit.Mir().callables.Get(unit.Mir().BodyOf(closure)).code),
      closure_(&unit.Mir().GetClosure(closure)),
      span_(code_->span),
      locals_(code_->locals.size(), std::nullopt) {
}

auto FunctionLowerer::TakeParam(mir::LocalId param) -> lir::LocalId {
  const lir::TypeId type = unit_->TranslateType(code_->locals.Get(param).type);
  const lir::LocalId value = fn_.AddArg(LocalLabel(*code_, param), type);
  // A move-only argument is handed over rather than lent, so the body owns it
  // from here.
  if (lir::IsMoveOnly(unit_->Lir(), type) && NeedsEnd(type)) {
    OpenScope(EndValue{.value = value});
  }
  return value;
}

auto FunctionLowerer::HandsOnAsLent(mir::LocalId param) const -> bool {
  const mir::TypeId type = code_->locals.Get(param).type;
  return code_->is_thunk &&
         !unit_->Mir().types.Get(type).IsReferenceOrPointerLike() &&
         !lir::IsMoveOnly(unit_->Lir(), unit_->TranslateType(type));
}

void FunctionLowerer::BindParam(mir::LocalId param, lir::LocalId argument) {
  if (HandsOnAsLent(param)) {
    lent_on_.emplace(param, argument);
    return;
  }
  // A parameter is a declared local whose first write is the incoming argument.
  // An argument the caller only lends is copied into a slot owning its value,
  // which the body may then write (LRM 13.5.1) and ends on its way out.
  const lir::TypeId type = fn_.locals.Get(argument).type;
  const lir::LocalId slot = OpenLocalSlot(param, type);
  AssignFrom(LocalPlace(slot), lir::Use{.value = argument});
  if (NeedsEnd(type)) {
    OpenScope(EndValueAt{.place = LocalPlace(slot)});
  }
}

auto FunctionLowerer::EmitInitialSuspend() -> diag::Result<void> {
  const lir::BlockId first = NewBlock();
  auto abandoned = ExitEntryAt(AbandonBlock(), 0);
  if (!abandoned) {
    return std::unexpected(std::move(abandoned.error()));
  }
  Terminate(lir::SuspendTerm{.resume = first, .abandoned = *abandoned});
  SetCurrent(first);
  return {};
}

auto FunctionLowerer::Run(
    const std::string& name) && -> diag::Result<lir::Function> {
  fn_.span = code_->span;
  const auto in_function = diag::FailureContext::InFunction(name, code_->span);
  const profiling::TimeTraceScope traced(
      "lower function", [&] { return name; });
  return diag::WithFallbackSpan(Lower(), code_->span);
}

auto FunctionLowerer::Lower() -> diag::Result<lir::Function> {
  // A coroutine-bodied callable keeps its coroutine result type: the call
  // protocol is carried by the type, and what the body answers says whether it
  // runs under that protocol or hands on an execution of it.
  fn_.result_type = unit_->TranslateType(code_->result_type);
  // What the body answers: its result, or for a coroutine the value it
  // completes with, since its call answers the execution and not that value.
  const bool is_coroutine = mir::IsCoroutine(unit_->Mir(), *code_);
  const lir::TypeId nothing =
      unit_->TranslateType(unit_->Mir().builtins.void_type);
  const bool answers_nothing = fn_.result_type == nothing;
  const lir::TypeId answered = unit_->TranslateType(
      is_coroutine ? unit_->Mir()
                         .types.Get(code_->result_type)
                         .Get<mir::CoroutineType>()
                         .payload
                   : code_->result_type);

  // The entry block exists first, so the arguments are taken there, ahead of
  // the body. A closure invoke's receiver names the storage its captures live
  // in, and leads the per-invocation parameters in the signature; a body that
  // takes its closure over owns the box as it owns any argument handed over.
  SetCurrent(cfg_.StartNewBlock());
  std::vector<std::pair<mir::LocalId, lir::LocalId>> taken;
  if (closure_ != nullptr) {
    if (!code_->receiver.has_value()) {
      throw InternalError(
          "mir_to_lir: a closure's body reads its captures through the "
          "closure, yet states no receiver");
    }
    taken.emplace_back(*code_->receiver, TakeParam(*code_->receiver));
  }
  for (const mir::LocalId param : code_->params) {
    taken.emplace_back(param, TakeParam(param));
  }
  if (answered != nothing) {
    fn_.return_place = fn_.locals.Add(
        lir::LocalDecl{
            .name = "return",
            .type = answered,
            .kind = lir::LocalKind::kPlace});
  }

  // What the caller lends lasts for the call, and a coroutine runs on after it
  // returns, so its parameters are its own before it first stops, as those of a
  // C++ coroutine are.
  for (const auto& [param, argument] : taken) {
    BindParam(param, argument);
  }
  // Everything from here runs as a stretch of the body, which belongs to
  // whoever drives it.
  const std::size_t bound = scopes_.size();
  std::optional<Region> top;
  if (is_coroutine) {
    auto suspended = EmitInitialSuspend();
    if (!suspended) {
      return std::unexpected(std::move(suspended.error()));
    }
    // The execution a coroutine's body is the top of takes whatever unwinds
    // out of the body and completes with it, so the whole body stands in a
    // region of its own within the extent of its parameters, as a C++
    // coroutine's body stands in a `try` whose handler hands what escaped to
    // its promise.
    top = Region{
        .handler = cfg_.StartNewCleanupBlock(),
        .caught = NewPlaceLocal(unit_->ControlEffectType())};
    OpenScope(*top);
  }
  auto lowered = LowerBlockInto(code_->Body());
  if (!lowered) {
    return std::unexpected(std::move(lowered.error()));
  }
  auto body_closed = CloseExtent(bound);
  if (!body_closed) {
    return std::unexpected(std::move(body_closed.error()));
  }
  // Falling off the end of a body that answers nothing, or of a coroutine's,
  // returns, which ends the parameters as every return does. A body that
  // answers a value states each of its returns.
  if ((is_coroutine || answers_nothing) && !Terminated()) {
    auto returned = ExitEntryAt(ReturnBlock(), 0);
    if (!returned) {
      return std::unexpected(std::move(returned.error()));
    }
    Terminate(lir::BranchTerm{.target = *returned});
  }
  if (top.has_value()) {
    auto completed = EmitCoroutineHandler(*top);
    if (!completed) {
      return std::unexpected(std::move(completed.error()));
    }
  }
  fn_.blocks = std::move(cfg_).Finish();
  return std::move(fn_);
}

auto FunctionLowerer::ConstructorOf(mir::ClassId cls) -> EnteredConstructor {
  return EnteredConstructor{
      .object_type = unit_->ClassValueType(cls),
      .callee = unit_->ConstructionCallTargetOf(cls)};
}

auto FunctionLowerer::UnwindDestinationHere()
    -> diag::Result<std::optional<lir::BlockId>> {
  diag::Result<CleanupNodeId> owed = UnwindNodeAt(scopes_.size());
  if (!owed) {
    return std::unexpected(std::move(owed.error()));
  }
  return UnwindDestinationOf(*owed);
}

auto FunctionLowerer::UnwindDestinationOf(CleanupNodeId node)
    -> std::optional<lir::BlockId> {
  if (node == CleanupTree::UnwindResumeRoot() &&
      !mir::IsCoroutine(unit_->Mir(), *code_)) {
    return std::nullopt;
  }
  return EntryOf(node);
}

auto FunctionLowerer::EntryOf(CleanupNodeId node) -> lir::BlockId {
  if (const std::optional<lir::BlockId> own = cleanups_.EntryOf(node)) {
    return *own;
  }
  return UnwindResumeBlock();
}

void FunctionLowerer::RefuseLeavingCleanupCode(
    const ScopeEntry& entry, std::string_view how) {
  if (std::holds_alternative<NoWayOut>(entry)) {
    throw InternalError(
        std::format(
            "mir_to_lir: a cleanup's code {}, though a cleanup leaves only by "
            "running to its end -- please report this as a bug",
            how));
  }
}

// Walking outward from the innermost open scope, the walk stops at the first
// scope whose node is known -- one found before, or a region, whose taking
// point takes what arrives -- or at the outermost, past which unwinding goes on
// out of the body. The nodes of the scopes inside the stop are then found from
// the outside in, each continuing to the one around it, so unwinding from
// inside many scopes is one loop over them, as clang pops its cleanup stack and
// rustc builds its drop tree.
auto FunctionLowerer::UnwindNodeAt(std::size_t depth)
    -> diag::Result<CleanupNodeId> {
  std::size_t first = depth;
  std::optional<CleanupNodeId> node;
  while (first > 0) {
    StackedScope& scope = scopes_[first - 1];
    RefuseLeavingCleanupCode(scope.entry, "can be unwound out of");
    if (scope.unwind_node.has_value()) {
      node = scope.unwind_node;
      break;
    }
    if (const auto* region = std::get_if<Region>(&scope.entry)) {
      node = cleanups_.TakingRoot(region->handler);
      scope.unwind_node = node;
      break;
    }
    --first;
  }
  if (!node.has_value()) {
    node = CleanupTree::UnwindResumeRoot();
  }
  for (std::size_t at = first; at < depth; ++at) {
    if (const auto* owed = std::get_if<Owed>(&scopes_[at].entry)) {
      const diag::Result<CleanupNodeId> made = NodeFor(owed->cleanup, *node);
      if (!made) {
        return made;
      }
      node = *made;
    }
    scopes_[at].unwind_node = node;
  }
  return *node;
}

auto FunctionLowerer::NodeFor(CleanupId cleanup, CleanupNodeId next)
    -> diag::Result<CleanupNodeId> {
  // Copied: lowering a cleanup's code adds cleanups of its own to the tree.
  const Cleanup owed = cleanups_.Get(cleanup);
  if (cleanups_.ResumesUnwinding(next) &&
      std::holds_alternative<StorageDead>(owed)) {
    return next;
  }
  if (const std::optional<CleanupNodeId> found =
          cleanups_.Find(cleanup, next)) {
    return *found;
  }
  const lir::BlockId saved = current_;
  const lir::BlockId entry =
      cleanups_.Unwinding(next) ? cfg_.StartNewCleanupBlock() : NewBlock();
  SetCurrent(entry);
  auto ran = RunCleanup(owed);
  if (!ran) {
    return std::unexpected(std::move(ran.error()));
  }
  // A cleanup whose code is empty runs nothing, so a way out reaching it goes
  // straight on, as rustc removes a landing pad that does nothing.
  if (current_ == entry && cfg_.TakeBackIfEmpty(entry)) {
    SetCurrent(saved);
    return next;
  }
  Terminate(lir::BranchTerm{.target = EntryOf(next)});
  SetCurrent(saved);
  return cleanups_.Insert(cleanup, next, entry);
}

auto FunctionLowerer::ExitEntryAt(lir::BlockId target, std::size_t depth)
    -> diag::Result<lir::BlockId> {
  const std::size_t top = scopes_.size();
  for (std::size_t at = depth; at < top; ++at) {
    RefuseLeavingCleanupCode(scopes_[at].entry, "is left before its end");
  }
  std::size_t first = top;
  std::optional<CleanupNodeId> node;
  while (first > depth) {
    const std::vector<ExitNode>& found = scopes_[first - 1].exit_nodes;
    const auto known = std::ranges::find_if(
        found, [&](const ExitNode& exit) { return exit.target == target; });
    if (known != found.end()) {
      node = known->node;
      break;
    }
    --first;
  }
  if (!node.has_value()) {
    node = cleanups_.Root(target);
  }
  for (std::size_t at = first; at < top; ++at) {
    if (const auto* owed = std::get_if<Owed>(&scopes_[at].entry)) {
      const diag::Result<CleanupNodeId> made = NodeFor(owed->cleanup, *node);
      if (!made) {
        return std::unexpected(made.error());
      }
      node = *made;
    }
    scopes_[at].exit_nodes.push_back(ExitNode{.target = target, .node = *node});
  }
  // An ordinary way out ends at the block it goes to.
  return EntryOf(*node);
}

auto FunctionLowerer::AbandonBlock() -> lir::BlockId {
  if (abandon_block_.has_value()) {
    return *abandon_block_;
  }
  const lir::BlockId block = cfg_.StartNewBlock();
  abandon_block_ = block;
  const lir::BlockId saved = current_;
  SetCurrent(block);
  Terminate(lir::AbandonTerm{});
  SetCurrent(saved);
  return block;
}

auto FunctionLowerer::ReturnBlock() -> lir::BlockId {
  if (return_block_.has_value()) {
    return *return_block_;
  }
  const lir::BlockId block = cfg_.StartNewBlock();
  return_block_ = block;
  const lir::BlockId saved = current_;
  SetCurrent(block);
  Terminate(lir::ReturnTerm{});
  SetCurrent(saved);
  return block;
}

auto FunctionLowerer::UnwindResumeBlock() -> lir::BlockId {
  if (unwind_resume_block_.has_value()) {
    return *unwind_resume_block_;
  }
  const lir::BlockId block = cfg_.StartNewCleanupBlock();
  unwind_resume_block_ = block;
  const lir::BlockId saved = current_;
  SetCurrent(block);
  Terminate(lir::UnwindResumeTerm{});
  SetCurrent(saved);
  return block;
}

auto FunctionLowerer::OpenHandler(const Region& region) -> diag::Result<void> {
  // What is not the design's goes on from the taking point to what the scopes
  // outside the region owe.
  const diag::Result<CleanupNodeId> outside = UnwindNodeAt(scopes_.size());
  if (!outside) {
    return std::unexpected(outside.error());
  }
  SetCurrent(region.handler);
  const lir::BlockId then = cfg_.StartNewBlock();
  Terminate(
      lir::ReceiveDepartureTerm{
          .departure =
              lir::Place{.base = lir::Use{.value = region.caught}, .chain = {}},
          .then = then,
          .otherwise = EntryOf(*outside)});
  SetCurrent(then);
  return {};
}

auto FunctionLowerer::EmitCoroutineHandler(const Region& top)
    -> diag::Result<void> {
  auto opened = OpenHandler(top);
  if (!opened) {
    return opened;
  }
  auto closed = CloseExtent(0);
  if (!closed) {
    return closed;
  }
  Terminate(
      lir::DepartTerm{
          .departure = Load(
              lir::Place{.base = lir::Use{.value = top.caught}, .chain = {}},
              unit_->ControlEffectType())});
  return {};
}

void FunctionLowerer::EmitInvoke(
    lir::CallInstr call, lir::Destination destination, lir::BlockId unwind) {
  const lir::BlockId returned = NewBlock();
  Terminate(
      lir::InvokeTerm{
          .destination = std::move(destination),
          .call = std::move(call),
          .returned = returned,
          .unwind = unwind});
  SetCurrent(returned);
}

auto FunctionLowerer::NewBlock() -> lir::BlockId {
  return cfg_.IsCleanup(current_) ? cfg_.StartNewCleanupBlock()
                                  : cfg_.StartNewBlock();
}

void FunctionLowerer::SetCurrent(lir::BlockId id) {
  current_ = id;
}

void FunctionLowerer::Terminate(lir::TerminatorData data) {
  cfg_.Terminate(
      current_, lir::Terminator{.data = std::move(data), .span = span_});
}

auto FunctionLowerer::Terminated() const -> bool {
  return cfg_.IsTerminated(current_);
}

void FunctionLowerer::ScheduleStorageDead(
    const lir::Destination& destination, std::optional<lir::LocalId> holding) {
  const auto* defined = std::get_if<lir::Transient>(&destination);
  if (defined == nullptr || !holding.has_value()) {
    return;
  }
  if (*holding == defined->value) {
    OpenScope(StorageDead{.of = defined->value});
    return;
  }
  held_in_.emplace(defined->value, LocalHolding(*holding));
}

void FunctionLowerer::ScheduleEndValue(
    const lir::Destination& destination, bool makes_value) {
  const auto* defined = std::get_if<lir::Transient>(&destination);
  if (defined != nullptr && makes_value &&
      NeedsEnd(fn_.locals.Get(defined->value).type)) {
    OpenScope(EndValue{.value = defined->value});
  }
}

auto FunctionLowerer::LocalHolding(lir::LocalId value) const -> lir::LocalId {
  const auto held = held_in_.find(value);
  return held == held_in_.end() ? value : held->second;
}

void FunctionLowerer::Assign(lir::Destination destination, lir::Rvalue value) {
  const bool makes_value = lir::MakesValue(
      unit_->Lir(), fn_, value,
      lir::DestinationType(unit_->Lir(), fn_, destination));
  ScheduleStorageDead(
      destination, lir::LocalHolding(unit_->Lir(), fn_, destination, value));
  EmitStatement(
      lir::AssignInstr{.destination = destination, .value = std::move(value)});
  ScheduleEndValue(destination, makes_value);
}

auto FunctionLowerer::NewTransient(lir::TypeId type) -> lir::LocalId {
  return fn_.locals.Add(
      lir::LocalDecl{.name = {}, .type = type, .kind = lir::LocalKind::kValue});
}

auto FunctionLowerer::Emit(lir::TypeId type, lir::Rvalue value)
    -> lir::Operand {
  const lir::LocalId result = NewTransient(type);
  Assign(lir::Transient{.value = result}, std::move(value));
  return lir::Use{.value = result};
}

auto FunctionLowerer::VoidValue() -> lir::Operand {
  return lir::ConstOperand{
      .value = {lir::ConstantRecord{}},
      .type = unit_->TranslateType(unit_->Mir().builtins.void_type)};
}

void FunctionLowerer::EmitStatement(lir::InstrData statement) {
  cfg_.Push(current_, lir::Instr{.data = std::move(statement), .span = span_});
}

void FunctionLowerer::EmitValueEnd(lir::Operand value) {
  Emit(
      unit_->TranslateType(unit_->Mir().builtins.void_type),
      lir::CallInstr{
          .target = lir::EndValueTarget{}, .args = {std::move(value)}});
}

void FunctionLowerer::MarkStorage(lir::StorageInstr::Op op, lir::LocalId of) {
  EmitStatement(lir::StorageInstr{.op = op, .of = of});
}

auto FunctionLowerer::NeedsEnd(lir::TypeId type) const -> bool {
  return lir::NeedsEnd(unit_->Lir(), type);
}

void FunctionLowerer::EmitCleanup(const EndValue& end) {
  EmitValueEnd(lir::Use{.value = end.value});
}

void FunctionLowerer::EmitCleanup(const EndValueAt& end) {
  EmitValueEnd(Load(end.place, lir::PlaceType(unit_->Lir(), fn_, end.place)));
}

void FunctionLowerer::EmitCleanup(const StorageDead& dead) {
  MarkStorage(lir::StorageInstr::Op::kDead, dead.of);
}

void FunctionLowerer::EmitCleanup(const EndStorage& end) {
  EmitStatement(lir::EndStorageInstr{.place = end.place});
}

void FunctionLowerer::EmitCleanup(const ReleaseStorage& release) {
  Emit(
      unit_->TranslateType(unit_->Mir().builtins.void_type),
      lir::CallInstr{
          .target =
              lir::DynamicStorageTarget{
                  .op = lir::DynamicStorageTarget::Op::kDeallocate},
          .args = {release.storage}});
}

auto FunctionLowerer::IsConsumedByCopy(const lir::Operand& value) const
    -> bool {
  const lir::TypeId type = lir::OperandType(fn_, value);
  return unit_->Types().Get(type).IsOwnedValue() &&
         lir::HasCopy(unit_->Lir(), type) && !OwedEndAt(value).has_value();
}

auto FunctionLowerer::ConsumeIntoTransient(lir::Operand value) -> lir::Rvalue {
  if (IsConsumedByCopy(value)) {
    return lir::CallInstr{.target = lir::CopyValueTarget{}, .args = {value}};
  }
  return lir::UseInstr{.operand = HandOn(std::move(value))};
}

void FunctionLowerer::AssignFrom(
    lir::Destination destination, lir::Operand value) {
  std::visit(
      Overloaded{
          // Taken by a transient, a value moved is the one value still, lying
          // in the same bytes.
          [&](lir::Transient& defined) {
            Assign(defined, ConsumeIntoTransient(std::move(value)));
          },
          [&](lir::Place& place) {
            if (IsConsumedByCopy(value)) {
              Assign(
                  std::move(place), lir::CallInstr{
                                        .target = lir::CopyValueTarget{},
                                        .args = {std::move(value)}});
              return;
            }
            Assign(
                std::move(place),
                lir::UseInstr{.operand = HandOn(std::move(value))});
          }},
      destination);
}

void FunctionLowerer::OpenScope(Cleanup cleanup) {
  if (const std::optional<lir::LocalId> owed = OwedValueOf(cleanup)) {
    owed_end_.insert_or_assign(*owed, scopes_.size());
  }
  scopes_.push_back(
      StackedScope{
          .entry = Owed{.cleanup = cleanups_.Add(std::move(cleanup))},
          .unwind_node = std::nullopt,
          .exit_nodes = {}});
}

void FunctionLowerer::OpenScope(Region region) {
  scopes_.push_back(
      StackedScope{
          .entry = region, .unwind_node = std::nullopt, .exit_nodes = {}});
}

void FunctionLowerer::PopScopesTo(std::size_t depth) {
  while (scopes_.size() > depth) {
    if (const Cleanup* owed = OwedAt(scopes_.size() - 1)) {
      if (const std::optional<lir::LocalId> value = OwedValueOf(*owed)) {
        owed_end_.erase(*value);
      }
    }
    scopes_.pop_back();
  }
}

auto FunctionLowerer::OwedAt(std::size_t index) const -> const Cleanup* {
  const auto* owed = std::get_if<Owed>(&scopes_[index].entry);
  return owed == nullptr ? nullptr : &cleanups_.Get(owed->cleanup);
}

auto FunctionLowerer::OwedEndAt(const lir::Operand& value) const
    -> std::optional<std::size_t> {
  const auto* use = std::get_if<lir::Use>(&value);
  if (use == nullptr) {
    return std::nullopt;
  }
  const auto owed = owed_end_.find(use->value);
  if (owed == owed_end_.end() ||
      !std::holds_alternative<EndValue>(*OwedAt(owed->second))) {
    return std::nullopt;
  }
  return owed->second;
}

auto FunctionLowerer::OwedEndOfLocal(mir::LocalId local) const
    -> std::optional<std::size_t> {
  const std::optional<lir::LocalId> slot = locals_[local.value];
  if (!slot.has_value()) {
    return std::nullopt;
  }
  const auto owed = owed_end_.find(*slot);
  if (owed == owed_end_.end() ||
      !std::holds_alternative<EndValueAt>(*OwedAt(owed->second))) {
    return std::nullopt;
  }
  return owed->second;
}

auto FunctionLowerer::HandOn(lir::Operand value) -> lir::Operand {
  if (!NeedsEnd(lir::OperandType(fn_, value))) {
    return value;
  }
  if (const std::optional<std::size_t> owed = OwedEndAt(value)) {
    PassEndAt(*owed);
    return value;
  }
  throw InternalError(
      "mir_to_lir: a value is handed on by a body that does not own it -- "
      "please report this as a bug");
}

auto FunctionLowerer::LendOrHandOn(lir::Operand value) -> lir::Operand {
  if (!lir::IsMoveOnly(unit_->Lir(), lir::OperandType(fn_, value))) {
    return value;
  }
  return HandOn(std::move(value));
}

void FunctionLowerer::PassEndAt(std::size_t index) {
  if (const std::optional<lir::LocalId> owed = OwedValueOf(*OwedAt(index))) {
    owed_end_.erase(*owed);
  }
  scopes_[index].entry = PassedOn{};
  // A node a way out recorded while the end was owed goes on running it, which
  // is right for that way out; one from here on must not, so this scope and
  // every one inside it find theirs afresh. Nodes are found from the outermost
  // scope in, so one scope with nothing found ends every chain that reaches
  // this one.
  for (std::size_t j = index; j < scopes_.size(); ++j) {
    StackedScope& scope = scopes_[j];
    if (j > index && !scope.unwind_node.has_value() &&
        scope.exit_nodes.empty()) {
      break;
    }
    scope.unwind_node = std::nullopt;
    scope.exit_nodes.clear();
  }
}

void FunctionLowerer::OweOnlyStorageAt(std::size_t index) {
  const lir::Place& held = std::get<EndValueAt>(*OwedAt(index)).place;
  const lir::Operand box = Load(held, lir::PlaceType(unit_->Lir(), fn_, held));
  PassEndAt(index);
  scopes_[index].entry =
      Owed{.cleanup = cleanups_.Add(ReleaseStorage{.storage = box})};
}

auto FunctionLowerer::NewPlaceLocal(lir::TypeId type) -> lir::LocalId {
  return fn_.locals.Add(
      lir::LocalDecl{.name = {}, .type = type, .kind = lir::LocalKind::kPlace});
}

auto FunctionLowerer::NewLiveSlot(lir::TypeId type) -> lir::LocalId {
  const lir::LocalId slot = NewPlaceLocal(type);
  MarkStorage(lir::StorageInstr::Op::kLive, slot);
  OpenScope(StorageDead{.of = slot});
  return slot;
}

auto FunctionLowerer::OpenLocalSlot(mir::LocalId local, lir::TypeId type)
    -> lir::LocalId {
  const lir::LocalId slot = NewLiveSlot(type);
  locals_[local.value] = slot;
  return slot;
}

auto FunctionLowerer::DeclareLocal(
    const mir::Block& block, mir::LocalId local,
    std::optional<mir::ExprId> init) -> diag::Result<void> {
  const mir::TypeId declared = code_->locals.Get(local).type;
  const lir::TypeId type = unit_->TranslateType(declared);
  const lir::LocalId slot = OpenLocalSlot(local, type);
  // A cell begins where its declaration is reached, so each entry to the
  // declaration is a fresh one (LRM 6.21), and takes what it holds from the
  // initialization that follows. Its end is owed before that initial value is
  // made, so a way out taken while making it ends the cell too.
  if (unit_->Mir().types.Get(declared).IsDeclaredBy(
          support::LibraryDecl::kCell)) {
    EmitStatement(lir::BeginStorageInstr{.place = LocalPlace(slot)});
    OpenScope(EndStorage{.place = LocalPlace(slot)});
    return {};
  }
  // A local declared with no value is machine data the code writes before it
  // reads, as a C variable declared without an initializer is.
  if (!init.has_value()) {
    return {};
  }
  // The initial value is made where the local lies, as rustc's
  // `expr_into_dest` builds a `let`'s initializer into its place, so a value
  // that never moves -- a closure -- is a local like any other.
  const std::size_t depth = scopes_.size();
  auto made = LowerExprInto(block, *init, LocalPlace(slot));
  if (!made) {
    return made;
  }
  auto closed = CloseExtent(depth);
  if (!closed) {
    return closed;
  }
  if (NeedsEnd(type)) {
    OpenScope(EndValueAt{.place = LocalPlace(slot)});
  }
  return {};
}

auto FunctionLowerer::Load(lir::Place place, lir::TypeId type) -> lir::Operand {
  return Emit(type, lir::LoadInstr{.place = std::move(place)});
}

auto FunctionLowerer::Store(
    lir::Place place, lir::Operand value, mir::TypeId stored) -> lir::Operand {
  // A frame slot of a type whose end does something ends the one it held
  // before taking the one it is given, and takes that one's end with it. What
  // it is given may lie inside what it held, as in `n = n.next`, so that is
  // made a value of its own first, as rustc evaluates the right-hand side of a
  // drop and replace. That is the assignment only where a value assigned is
  // left as what it was given: an array with a queue dimension keeps the bounds
  // it was built with, as a C++ container keeps an allocator that is not always
  // equal to another, so it is assigned where it lies.
  if (lir::IsPlaceLocal(fn_, place.base) && place.chain.empty() &&
      !mir::HasQueueDimension(unit_->Mir().types, stored)) {
    const lir::TypeId type =
        fn_.locals.Get(std::get<lir::Use>(place.base).value).type;
    if (NeedsEnd(type)) {
      if (IsConsumedByCopy(value)) {
        value = Emit(type, ConsumeIntoTransient(std::move(value)));
      }
      EmitValueEnd(Load(place, type));
      AssignFrom(std::move(place), std::move(value));
      return VoidValue();
    }
  }
  EmitStatement(
      lir::StoreInstr{.place = std::move(place), .value = std::move(value)});
  return VoidValue();
}

auto FunctionLowerer::StorageAt(lir::Operand address) -> lir::Place {
  return lir::Place{
      .base = std::move(address),
      .chain = {lir::Projection{lir::DerefProjection{}}}};
}

auto FunctionLowerer::LowerBlockInto(const mir::Block& block)
    -> diag::Result<void> {
  const std::size_t depth = scopes_.size();
  auto lowered = LowerStatementsInto(block);
  if (!lowered) {
    return lowered;
  }
  return CloseExtent(depth);
}

auto FunctionLowerer::LowerBlockExpr(const mir::Block& scope, mir::ExprId value)
    -> diag::Result<lir::Operand> {
  // With no steps, nothing ends with the block, which is its value.
  if (scope.root_stmts.empty()) {
    return LowerExpr(scope, value);
  }
  const std::size_t depth = scopes_.size();
  auto lowered = LowerStatementsInto(scope);
  if (!lowered) {
    return std::unexpected(std::move(lowered.error()));
  }
  auto yielded = LowerExpr(scope, value);
  if (!yielded) {
    return yielded;
  }
  lir::Operand carried = *std::move(yielded);
  // A value lent by storage it lies in is copied out before the block ends,
  // as a C++ `return` makes its result, whichever storage lent it.
  if (IsConsumedByCopy(carried)) {
    const lir::TypeId type = lir::OperandType(fn_, carried);
    carried = Emit(type, ConsumeIntoTransient(std::move(carried)));
  }
  auto closed = CloseExtentYielding(depth, carried);
  if (!closed) {
    return std::unexpected(std::move(closed.error()));
  }
  return carried;
}

auto FunctionLowerer::LowerBlockExprInto(
    const mir::Block& scope, mir::ExprId value,
    const lir::Destination& destination) -> diag::Result<void> {
  const std::size_t depth = scopes_.size();
  auto lowered = LowerStatementsInto(scope);
  if (!lowered) {
    return lowered;
  }
  auto made = LowerExprInto(scope, value, destination);
  if (!made) {
    return made;
  }
  // Storage the destination names was there before the block, and a value
  // made into a transient is owed from inside it.
  const auto* defined = std::get_if<lir::Transient>(&destination);
  if (defined == nullptr) {
    return CloseExtent(depth);
  }
  return CloseExtentYielding(depth, lir::Use{.value = defined->value});
}

auto FunctionLowerer::CloseExtentYielding(
    std::size_t depth, const lir::Operand& yielded) -> diag::Result<void> {
  std::vector<Cleanup> carried_out;
  const auto carry_out = [&](std::size_t index) {
    carried_out.push_back(*OwedAt(index));
    PassEndAt(index);
  };
  if (const auto* use = std::get_if<lir::Use>(&yielded)) {
    const lir::LocalId holding = LocalHolding(use->value);
    for (std::size_t at = depth; at < scopes_.size(); ++at) {
      const Cleanup* owed = OwedAt(at);
      const auto* dead =
          owed == nullptr ? nullptr : std::get_if<StorageDead>(owed);
      if (dead != nullptr && dead->of == holding) {
        carry_out(at);
        break;
      }
    }
  }
  if (const std::optional<std::size_t> end = OwedEndAt(yielded);
      end.has_value() && *end >= depth) {
    carry_out(*end);
  }
  auto closed = CloseExtent(depth);
  if (!closed) {
    return closed;
  }
  for (Cleanup& owed : carried_out) {
    OpenScope(std::move(owed));
  }
  return {};
}

auto FunctionLowerer::CloseExtent(std::size_t depth) -> diag::Result<void> {
  if (!Terminated()) {
    auto cleaned = RunCleanupsDownTo(depth);
    if (!cleaned) {
      return cleaned;
    }
  }
  PopScopesTo(depth);
  return {};
}

auto FunctionLowerer::LowerDiscardedInto(
    const mir::Block& block, mir::ExprId id) -> diag::Result<void> {
  const std::size_t depth = scopes_.size();
  auto lowered = LowerExpr(block, id);
  if (!lowered) {
    return std::unexpected(std::move(lowered.error()));
  }
  return CloseExtent(depth);
}

auto FunctionLowerer::LowerStatementsInto(const mir::Block& block)
    -> diag::Result<void> {
  for (const mir::StmtId sid : block.root_stmts) {
    if (Terminated()) {
      // Control left this sequence -- a return, a break, a continue. What
      // follows in the same brace level is unreachable and has no lowering.
      break;
    }
    auto lowered = LowerStmtInto(block, block.stmts.Get(sid));
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
  }
  return {};
}

auto FunctionLowerer::LowerStmtInto(
    const mir::Block& block, const mir::Stmt& stmt) -> diag::Result<void> {
  const diag::ApplySpanId from(span_, stmt.span);
  diag::Result<void> lowered = std::visit(
      Overloaded{
          [](const mir::EmptyStmt&) -> diag::Result<void> { return {}; },
          [&](const mir::ExprStmt& s) -> diag::Result<void> {
            return LowerDiscardedInto(block, s.expr);
          },
          [&](const mir::BlockStmt& s) -> diag::Result<void> {
            return LowerBlockStmtInto(block, s);
          },
          [&](const mir::TryStmt& s) -> diag::Result<void> {
            return LowerTryInto(block, s);
          },
          // A raise says the region holding this departure declines it,
          // never that a new effect starts here, so what carries on outward
          // is the one the statement names -- which is the departure the
          // region received, and not always what the unwinder brought it.
          [&](const mir::RaiseStmt& s) -> diag::Result<void> {
            auto effect = LowerExpr(block, s.effect);
            if (!effect) {
              return std::unexpected(std::move(effect.error()));
            }
            return LeaveCarrying(*std::move(effect));
          },
          [&](const mir::FinallyStmt& s) -> diag::Result<void> {
            return LowerFinallyInto(block, s);
          },
          [&](const mir::LocalDeclStmt& s) -> diag::Result<void> {
            return DeclareLocal(block, s.target, s.init);
          },
          [&](const mir::IfStmt& s) -> diag::Result<void> {
            return LowerIfInto(block, s);
          },
          [&](const mir::SwitchStmt& s) -> diag::Result<void> {
            return LowerSwitchInto(block, s);
          },
          [&](const mir::ForStmt& s) -> diag::Result<void> {
            return LowerForInto(block, s);
          },
          [&](const mir::WhileStmt& s) -> diag::Result<void> {
            return LowerWhileInto(block, s);
          },
          [&](const mir::DoWhileStmt& s) -> diag::Result<void> {
            return LowerDoWhileInto(block, s);
          },
          [&](const mir::BreakStmt& s) -> diag::Result<void> {
            return LowerBreakInto(s);
          },
          [&](const mir::ContinueStmt&) -> diag::Result<void> {
            return LowerContinueInto();
          },
          [&](const mir::ReturnStmt& s) -> diag::Result<void> {
            return LowerReturnInto(block, s);
          }},
      stmt.data);
  return diag::WithFallbackSpan(std::move(lowered), span_);
}

auto FunctionLowerer::LowerIfInto(
    const mir::Block& block, const mir::IfStmt& stmt) -> diag::Result<void> {
  auto condition = LowerCondition(block, stmt.condition);
  if (!condition) {
    return std::unexpected(std::move(condition.error()));
  }
  const lir::BlockId then_id = NewBlock();
  const lir::BlockId else_id = NewBlock();
  const lir::BlockId merge_id = NewBlock();
  Terminate(
      lir::CondBranchTerm{
          .condition = *std::move(condition),
          .if_true = then_id,
          .if_false = else_id});

  SetCurrent(then_id);
  auto then_lowered = LowerBlockInto(block.child_scopes.Get(stmt.then_scope));
  if (!then_lowered) {
    return std::unexpected(std::move(then_lowered.error()));
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = merge_id});
  }

  SetCurrent(else_id);
  if (stmt.else_scope.has_value()) {
    auto else_lowered =
        LowerBlockInto(block.child_scopes.Get(*stmt.else_scope));
    if (!else_lowered) {
      return std::unexpected(std::move(else_lowered.error()));
    }
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = merge_id});
  }

  SetCurrent(merge_id);
  return {};
}

// The discriminant is a full-expression, and the machine integer it settles
// owns nothing, so everything made while settling it ends before the
// dispatch. Every case, and the default, ends at one join.
auto FunctionLowerer::LowerSwitchInto(
    const mir::Block& block, const mir::SwitchStmt& stmt)
    -> diag::Result<void> {
  const std::size_t depth = scopes_.size();
  auto discriminant = LowerExpr(block, stmt.discriminant);
  if (!discriminant) {
    return std::unexpected(std::move(discriminant.error()));
  }
  if (auto closed = CloseExtent(depth); !closed) {
    return std::unexpected(std::move(closed.error()));
  }

  const lir::BlockId merge_id = NewBlock();
  const auto run = [&](mir::BlockId body) -> diag::Result<lir::BlockId> {
    const lir::BlockId entry = NewBlock();
    const lir::BlockId saved = current_;
    SetCurrent(entry);
    if (auto lowered = LowerBlockInto(block.child_scopes.Get(body)); !lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    if (!Terminated()) {
      Terminate(lir::BranchTerm{.target = merge_id});
    }
    SetCurrent(saved);
    return entry;
  };

  std::vector<lir::SwitchTarget> targets;
  for (const mir::SwitchCase& selected : stmt.cases) {
    auto entry = run(selected.body);
    if (!entry) {
      return std::unexpected(std::move(entry.error()));
    }
    for (const std::int64_t value : selected.values) {
      targets.push_back(lir::SwitchTarget{.value = value, .target = *entry});
    }
  }
  lir::BlockId otherwise = merge_id;
  if (stmt.default_body.has_value()) {
    auto entry = run(*stmt.default_body);
    if (!entry) {
      return std::unexpected(std::move(entry.error()));
    }
    otherwise = *entry;
  }
  Terminate(
      lir::SwitchTerm{
          .discriminant = *std::move(discriminant),
          .targets = std::move(targets),
          .otherwise = otherwise});
  SetCurrent(merge_id);
  return {};
}

// A labeled block is the target of a break naming it, which goes on at the
// statement after the block; a block no break names is its statements.
auto FunctionLowerer::LowerBlockStmtInto(
    const mir::Block& block, const mir::BlockStmt& stmt) -> diag::Result<void> {
  if (!stmt.break_label.has_value()) {
    return LowerBlockInto(block.child_scopes.Get(stmt.scope));
  }
  const lir::BlockId exit_id = NewBlock();
  breakable_scopes_.push_back(
      BreakableScope{
          .label = stmt.break_label,
          .continue_target = std::nullopt,
          .break_target = exit_id,
          .scope_depth = scopes_.size()});
  auto body = LowerBlockInto(block.child_scopes.Get(stmt.scope));
  breakable_scopes_.pop_back();
  if (!body) {
    return std::unexpected(std::move(body.error()));
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = exit_id});
  }
  SetCurrent(exit_id);
  return {};
}

auto FunctionLowerer::LowerWhileInto(
    const mir::Block& block, const mir::WhileStmt& stmt) -> diag::Result<void> {
  const lir::BlockId header_id = NewBlock();
  const lir::BlockId body_id = NewBlock();
  const lir::BlockId exit_id = NewBlock();
  Terminate(lir::BranchTerm{.target = header_id});

  SetCurrent(header_id);
  auto condition = LowerCondition(block, stmt.condition);
  if (!condition) {
    return std::unexpected(std::move(condition.error()));
  }
  Terminate(
      lir::CondBranchTerm{
          .condition = *std::move(condition),
          .if_true = body_id,
          .if_false = exit_id});

  SetCurrent(body_id);
  breakable_scopes_.push_back(
      BreakableScope{
          .label = stmt.break_label,
          .continue_target = header_id,
          .break_target = exit_id,
          .scope_depth = scopes_.size()});
  auto body = LowerBlockInto(block.child_scopes.Get(stmt.scope));
  breakable_scopes_.pop_back();
  if (!body) {
    return std::unexpected(std::move(body.error()));
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = header_id});
  }

  SetCurrent(exit_id);
  return {};
}

auto FunctionLowerer::LowerDoWhileInto(
    const mir::Block& block, const mir::DoWhileStmt& stmt)
    -> diag::Result<void> {
  const lir::BlockId body_id = NewBlock();
  const lir::BlockId latch_id = NewBlock();
  const lir::BlockId exit_id = NewBlock();
  Terminate(lir::BranchTerm{.target = body_id});

  SetCurrent(body_id);
  breakable_scopes_.push_back(
      BreakableScope{
          .label = stmt.break_label,
          .continue_target = latch_id,
          .break_target = exit_id,
          .scope_depth = scopes_.size()});
  auto body = LowerBlockInto(block.child_scopes.Get(stmt.scope));
  breakable_scopes_.pop_back();
  if (!body) {
    return std::unexpected(std::move(body.error()));
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = latch_id});
  }

  SetCurrent(latch_id);
  auto condition = LowerCondition(block, stmt.condition);
  if (!condition) {
    return std::unexpected(std::move(condition.error()));
  }
  Terminate(
      lir::CondBranchTerm{
          .condition = *std::move(condition),
          .if_true = body_id,
          .if_false = exit_id});

  SetCurrent(exit_id);
  return {};
}

auto FunctionLowerer::LowerForInto(
    const mir::Block& block, const mir::ForStmt& stmt) -> diag::Result<void> {
  for (const mir::ForInit& init : stmt.init) {
    auto lowered = std::visit(
        Overloaded{
            [&](const mir::ForInitDecl& decl) -> diag::Result<void> {
              return DeclareLocal(block, decl.induction_var, decl.init);
            },
            [&](const mir::ForInitExpr& expr) -> diag::Result<void> {
              return LowerDiscardedInto(block, expr.expr);
            }},
        init);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
  }

  const lir::BlockId header_id = NewBlock();
  const lir::BlockId body_id = NewBlock();
  const lir::BlockId step_id = NewBlock();
  const lir::BlockId exit_id = NewBlock();
  Terminate(lir::BranchTerm{.target = header_id});

  SetCurrent(header_id);
  if (stmt.condition.has_value()) {
    auto condition = LowerCondition(block, *stmt.condition);
    if (!condition) {
      return std::unexpected(std::move(condition.error()));
    }
    Terminate(
        lir::CondBranchTerm{
            .condition = *std::move(condition),
            .if_true = body_id,
            .if_false = exit_id});
  } else {
    Terminate(lir::BranchTerm{.target = body_id});
  }

  SetCurrent(body_id);
  breakable_scopes_.push_back(
      BreakableScope{
          .label = stmt.break_label,
          .continue_target = step_id,
          .break_target = exit_id,
          .scope_depth = scopes_.size()});
  auto body = LowerBlockInto(block.child_scopes.Get(stmt.scope));
  breakable_scopes_.pop_back();
  if (!body) {
    return std::unexpected(std::move(body.error()));
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = step_id});
  }

  SetCurrent(step_id);
  for (const mir::ExprId step : stmt.step) {
    if (Terminated()) {
      // A step that never returns, such as `$finish`, leaves the ones after it
      // unreachable.
      break;
    }
    auto lowered = LowerDiscardedInto(block, step);
    if (!lowered) {
      return lowered;
    }
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = header_id});
  }

  SetCurrent(exit_id);
  return {};
}

auto FunctionLowerer::LowerBreakInto(const mir::BreakStmt& stmt)
    -> diag::Result<void> {
  // A break leaves the statement that carries the label it names, however
  // deep inside it the break stands.
  for (const BreakableScope& left : std::views::reverse(breakable_scopes_)) {
    if (left.label == stmt.target) {
      auto entered = ExitEntryAt(left.break_target, left.scope_depth);
      if (!entered) {
        return std::unexpected(std::move(entered.error()));
      }
      Terminate(lir::BranchTerm{.target = *entered});
      return {};
    }
  }
  throw InternalError("mir_to_lir: break outside of any matching statement");
}

auto FunctionLowerer::LowerContinueInto() -> diag::Result<void> {
  for (const BreakableScope& loop : std::views::reverse(breakable_scopes_)) {
    if (loop.continue_target.has_value()) {
      auto entered = ExitEntryAt(*loop.continue_target, loop.scope_depth);
      if (!entered) {
        return std::unexpected(std::move(entered.error()));
      }
      Terminate(lir::BranchTerm{.target = *entered});
      return {};
    }
  }
  throw InternalError("mir_to_lir: continue outside of any loop");
}

auto FunctionLowerer::Promise() -> lir::Operand {
  return lir::PromiseAddress{
      .type =
          AddressType(unit_->TranslateType(unit_->Mir().builtins.void_type))};
}

auto FunctionLowerer::CurrentRuntime() -> lir::Operand {
  return Emit(
      unit_->TranslateType(unit_->Mir().builtins.effects),
      lir::CallInstr{
          .target =
              lir::BuiltinTarget{.fn = support::BuiltinFn::kCurrentRuntime},
          .args = {}});
}

auto FunctionLowerer::OwedValueOf(const Cleanup& cleanup)
    -> std::optional<lir::LocalId> {
  if (const auto* end = std::get_if<EndValue>(&cleanup)) {
    return end->value;
  }
  // What a frame slot holds is found by the slot; a part of a value being built
  // is found by nothing, since only the whole's builder passes its end on.
  if (const auto* end = std::get_if<EndValueAt>(&cleanup);
      end != nullptr && end->place.chain.empty()) {
    if (const auto* slot = std::get_if<lir::Use>(&end->place.base)) {
      return slot->value;
    }
  }
  return std::nullopt;
}

auto FunctionLowerer::RunCleanup(const Cleanup& cleanup) -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [&](const RunFinally& finally) -> diag::Result<void> {
            return LowerCleanupInto(finally);
          },
          [&](const EndValue& end) -> diag::Result<void> {
            EmitCleanup(end);
            return {};
          },
          [&](const EndValueAt& end) -> diag::Result<void> {
            EmitCleanup(end);
            return {};
          },
          [&](const StorageDead& dead) -> diag::Result<void> {
            EmitCleanup(dead);
            return {};
          },
          [&](const EndStorage& end) -> diag::Result<void> {
            EmitCleanup(end);
            return {};
          },
          [&](const ReleaseStorage& release) -> diag::Result<void> {
            EmitCleanup(release);
            return {};
          }},
      cleanup);
}

auto FunctionLowerer::RunCleanupsDownTo(std::size_t depth)
    -> diag::Result<void> {
  for (std::size_t i = scopes_.size(); i > depth; --i) {
    const Cleanup* owed = OwedAt(i - 1);
    if (owed == nullptr) {
      continue;
    }
    // Copied: lowering a cleanup's code adds cleanups of its own to the tree.
    const Cleanup running = *owed;
    if (auto lowered = RunCleanup(running); !lowered) {
      return lowered;
    }
  }
  return {};
}

auto FunctionLowerer::LowerCleanupInto(const RunFinally& cleanup)
    -> diag::Result<void> {
  std::vector<StackedScope> outside = std::exchange(scopes_, {});
  std::unordered_map<lir::LocalId, std::size_t> outside_ends =
      std::exchange(owed_end_, {});
  std::vector<BreakableScope> outside_breaks =
      std::exchange(breakable_scopes_, {});
  scopes_.push_back(
      StackedScope{
          .entry = NoWayOut{}, .unwind_node = std::nullopt, .exit_nodes = {}});
  auto lowered =
      LowerBlockInto(cleanup.owner->child_scopes.Get(cleanup.cleanup));
  scopes_ = std::move(outside);
  owed_end_ = std::move(outside_ends);
  breakable_scopes_ = std::move(outside_breaks);
  return lowered;
}

auto FunctionLowerer::SuspendIf(lir::Operand park) -> diag::Result<void> {
  const lir::BlockId parked = NewBlock();
  const lir::BlockId resume = NewBlock();
  Terminate(
      lir::CondBranchTerm{
          .condition = std::move(park), .if_true = parked, .if_false = resume});
  SetCurrent(parked);
  auto abandoned = ExitEntryAt(AbandonBlock(), 0);
  if (!abandoned) {
    return std::unexpected(std::move(abandoned.error()));
  }
  Terminate(lir::SuspendTerm{.resume = resume, .abandoned = *abandoned});
  SetCurrent(resume);
  return {};
}

auto FunctionLowerer::LeaveCarrying(lir::Operand effect) -> diag::Result<void> {
  // Declining puts the departure back on its way, and a region outside this
  // one is entitled to the same chance at it that this one just had, so the
  // decline is itself a point it can leave from.
  auto declined = EmitCallTo(
      lir::ControlEffectTarget{
          .op = lir::ControlEffectTarget::Op::kDeclineDeparture},
      {std::move(effect)},
      unit_->TranslateType(unit_->Mir().builtins.void_type));
  if (!declined) {
    return std::unexpected(std::move(declined.error()));
  }
  return {};
}

auto FunctionLowerer::TakeDepartureIfDue() -> diag::Result<void> {
  lir::Operand runtime = CurrentRuntime();
  const lir::TypeId void_type =
      unit_->TranslateType(unit_->Mir().builtins.void_type);
  auto taken = EmitCallTo(
      lir::ControlEffectTarget{
          .op = lir::ControlEffectTarget::Op::kTakeDepartureIfDue},
      {std::move(runtime)}, void_type);
  if (!taken) {
    return std::unexpected(std::move(taken.error()));
  }
  return {};
}

auto FunctionLowerer::LowerFinallyInto(
    const mir::Block& block, const mir::FinallyStmt& stmt)
    -> diag::Result<void> {
  const std::size_t depth = scopes_.size();
  OpenScope(RunFinally{.owner = &block, .cleanup = stmt.cleanup});
  auto body = LowerBlockInto(block.child_scopes.Get(stmt.body));
  PopScopesTo(depth);
  if (!body) {
    return std::unexpected(std::move(body.error()));
  }
  // Falling off the body's end is the one way out the body does not state
  // itself, so it is the one the region states here.
  if (Terminated()) {
    return {};
  }
  return LowerCleanupInto(RunFinally{.owner = &block, .cleanup = stmt.cleanup});
}

auto FunctionLowerer::LowerTryInto(
    const mir::Block& block, const mir::TryStmt& stmt) -> diag::Result<void> {
  const lir::BlockId handler_id = cfg_.StartNewCleanupBlock();
  const lir::BlockId merge_id = NewBlock();

  // The effect is received where unwinding is taken and read by the handler's
  // statements, which may stand in other blocks, so it is frame storage rather
  // than a value in flight.
  const lir::LocalId caught =
      NewPlaceLocal(unit_->TranslateType(code_->locals.Get(stmt.caught).type));
  locals_[stmt.caught.value] = caught;
  const Region region{.handler = handler_id, .caught = caught};

  OpenScope(region);
  auto body = LowerBlockInto(block.child_scopes.Get(stmt.body));
  PopScopesTo(scopes_.size() - 1);
  if (!body) {
    return std::unexpected(std::move(body.error()));
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = merge_id});
  }

  const std::size_t depth = scopes_.size();
  auto opened = OpenHandler(region);
  if (!opened) {
    return opened;
  }
  auto handler = LowerBlockInto(block.child_scopes.Get(stmt.handler));
  if (!handler) {
    return std::unexpected(std::move(handler.error()));
  }
  // Reaching the handler's end is what claiming the effect amounts to:
  // execution resumes past the region (LRM 9.6.2), once what the handler's own
  // scopes owe has run.
  auto closed = CloseExtent(depth);
  if (!closed) {
    return closed;
  }
  if (!Terminated()) {
    Terminate(lir::BranchTerm{.target = merge_id});
  }

  SetCurrent(merge_id);
  return {};
}

auto FunctionLowerer::LowerCondition(const mir::Block& block, mir::ExprId id)
    -> diag::Result<lir::Operand> {
  // A condition arrives already reduced to a predicate at HIR-to-MIR, so it
  // lowers to the machine boolean a branch tests directly. The reduction is
  // stated upstream and lowered like any other value here, never re-derived
  // from the operand's type; a condition that did not arrive reduced is an
  // upstream defect. It is a full-expression, and the predicate it settles owns
  // nothing, so everything made while settling it ends before the branch.
  const std::size_t depth = scopes_.size();
  auto value = LowerExpr(block, id);
  if (!value) {
    return value;
  }
  if (lir::OperandType(fn_, *value) != unit_->MachineBoolType()) {
    throw InternalError(
        "mir_to_lir: a condition did not arrive as a reduced predicate");
  }
  auto closed = CloseExtent(depth);
  if (!closed) {
    return std::unexpected(std::move(closed.error()));
  }
  return value;
}

auto FunctionLowerer::FieldStep(const mir::FieldRef& field) -> lir::Projection {
  const auto member = [](lir::TypeId declared_by, auto slot) {
    return lir::Projection{lir::MemberProjection{
        .member = lir::StatedMemberRef{
            .declared_by = declared_by, .slot = lir::MemberSlot{slot.value}}}};
  };
  return std::visit(
      Overloaded{
          [&](const mir::ClassFieldTarget& t) {
            return member(unit_->ClassValueType(t.owner), t.slot);
          },
          [&](const mir::ClosureFieldTarget& t) {
            return member(unit_->ClosureValueType(t.owner), t.slot);
          },
          [](const mir::ComponentFieldTarget& t) {
            return lir::Projection{
                lir::ComponentProjection{.index = t.position}};
          },
          [](const mir::TagCheckedMemberTarget&) -> lir::Projection {
            throw InternalError(
                "mir_to_lir: a member of a tagged union still owes its check "
                "of the tag, which a legalized unit has stated -- please "
                "report this as a bug");
          }},
      field);
}

namespace {

// Where a run-time class holds what `fn` reads off one, where it does.
auto RunTimeClassReadOf(support::BuiltinFn fn)
    -> std::optional<RunTimeClassRead> {
  using abi::ResolvedMethod;
  using abi::RunTimeClass;
  using support::BuiltinFn;
  const auto at = [](auto member) {
    return base::ComponentIndex{
        static_cast<std::uint32_t>(abi::PositionOf(member))};
  };
  const auto entry = [&](auto member) {
    return RunTimeClassRead{
        .member = at(member),
        .from = RunTimeClassRead::Entry{.part = std::nullopt}};
  };
  const auto method = [&](auto part) {
    return RunTimeClassRead{
        .member = at(&RunTimeClass::resolved_methods),
        .from = RunTimeClassRead::Entry{.part = at(part)}};
  };
  static const std::unordered_map<BuiltinFn, RunTimeClassRead> kReads{
      {BuiltinFn::kRunTimeClassInstance, entry(&RunTimeClass::instances)},
      {BuiltinFn::kRunTimeClassResolvedClass,
       entry(&RunTimeClass::resolved_classes)},
      {BuiltinFn::kRunTimeClassResolvedMethod, method(&ResolvedMethod::code)},
      {BuiltinFn::kRunTimeClassOfResolvedMethod,
       method(&ResolvedMethod::run_time_class)},
      {BuiltinFn::kRunTimeClassResolvedValue,
       entry(&RunTimeClass::resolved_values)},
      {BuiltinFn::kRunTimeClassPrimarySuper,
       entry(&RunTimeClass::primary_supers)},
      {BuiltinFn::kRunTimeClassStatics,
       {.member = at(&RunTimeClass::statics),
        .from = RunTimeClassRead::Pointed{}}}};
  const auto found = kReads.find(fn);
  if (found == kReads.end()) return std::nullopt;
  return found->second;
}

// Whether a call names a library entry answering with a reference to what the
// capability wrapper it is taken on holds.
auto AnswersReferenceToContents(const mir::CallExpr& call) -> bool {
  const std::optional<support::BuiltinFn> fn = mir::DirectBuiltinFn(call);
  if (!fn.has_value()) {
    return false;
  }
  switch (support::RuntimeEntryOf(*fn).answer) {
    case support::EntryAnswer::kReferenceToContents:
      return true;
    case support::EntryAnswer::kNewValue:
    case support::EntryAnswer::kReferenceToSampledContents:
    case support::EntryAnswer::kReadOnlyReferenceIntoTheReceiver:
    case support::EntryAnswer::kMutableReferenceIntoTheReceiver:
      return false;
  }
  throw InternalError("mir_to_lir: unknown entry answer");
}

// The call a dereference opens, where `step` is the dereference of a call
// answering a reference into its receiver: an element's read or write form.
auto ReferencedPartCall(const mir::Block& block, mir::ExprId step)
    -> const mir::CallExpr* {
  const auto* opened = std::get_if<mir::DerefExpr>(&block.exprs.Get(step).data);
  if (opened == nullptr) {
    return nullptr;
  }
  const auto* call =
      std::get_if<mir::CallExpr>(&block.exprs.Get(opened->pointer).data);
  return call != nullptr && mir::AnswersReferenceIntoReceiver(*call) ? call
                                                                     : nullptr;
}

}  // namespace

auto FunctionLowerer::ElementPlace(
    const mir::Block& block, const mir::CallExpr& element)
    -> diag::Result<lir::Place> {
  const std::optional<mir::ExprId> whole = mir::CalleeReceiver(element.callee);
  if (!whole.has_value()) {
    throw InternalError(
        "mir_to_lir: a reference into a receiver is taken on one, and this "
        "call names none -- please report this as a bug");
  }
  auto place = PlaceHolding(block, *whole);
  if (!place) {
    return std::unexpected(std::move(place.error()));
  }
  auto coordinates = LowerEachExpr(block, element.arguments);
  if (!coordinates) {
    return std::unexpected(std::move(coordinates.error()));
  }
  place->chain.emplace_back(
      lir::ElementProjection{.coordinates = *std::move(coordinates)});
  return place;
}

auto FunctionLowerer::PlaceHolding(const mir::Block& block, mir::ExprId id)
    -> diag::Result<lir::Place> {
  if (mir::IsPlace(block.exprs.Get(id).data) ||
      mir::NamesAConstant(block.exprs.Get(id).data)) {
    return LowerPlace(block, id);
  }
  auto value = LowerExpr(block, id);
  if (!value) {
    return std::unexpected(std::move(value.error()));
  }
  return LocalPlace(HeldInSlot(
      *std::move(value), unit_->TranslateType(block.exprs.Get(id).type)));
}

auto FunctionLowerer::HeldInSlot(lir::Operand value, lir::TypeId type)
    -> lir::LocalId {
  const lir::LocalId slot = NewLiveSlot(type);
  AssignFrom(LocalPlace(slot), std::move(value));
  if (NeedsEnd(type)) {
    OpenScope(EndValueAt{.place = LocalPlace(slot)});
  }
  return slot;
}

auto FunctionLowerer::Land(lir::Operand designation, lir::TypeId value)
    -> diag::Result<lir::Place> {
  auto part = EmitCallTo(
      lir::OpenWriteTarget{
          .op = lir::OpenWriteTarget::Op::kLand, .value = value},
      {std::move(designation)}, AddressType(value));
  if (!part) {
    return std::unexpected(std::move(part.error()));
  }
  return StorageAt(*std::move(part));
}

auto FunctionLowerer::AddressType(lir::TypeId value) -> lir::TypeId {
  return unit_->Types().Intern(
      lir::Type{lir::PointerType{
          .pointee = value,
          .ownership = lir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kMutable}});
}

auto FunctionLowerer::WrapperOperand(
    const mir::Block& block, mir::ExprId wrapper)
    -> diag::Result<lir::Operand> {
  return mir::IsPlace(block.exprs.Get(wrapper).data)
             ? LowerRead(block, wrapper)
             : LowerExpr(block, wrapper);
}

auto FunctionLowerer::WrapperContentsPlace(
    const mir::Block& block, mir::ExprId wrapper) -> diag::Result<lir::Place> {
  const mir::Type& wrapper_ty =
      unit_->Mir().types.Get(block.exprs.Get(wrapper).type);
  // A wrapper that is itself storage -- a variable's cell, a net of either
  // kind -- is storage the chain has already reached, so naming what it
  // represents extends that chain by one step. Everything else here refers to
  // storage elsewhere: a pointer, a reference, the driver handle a net issued
  // are values, and a value opens a chain rather than continuing one.
  if (wrapper_ty.DereferencesToStorage() && wrapper_ty.IsAddressOnly()) {
    auto place = LowerPlace(block, wrapper);
    if (!place) {
      return std::unexpected(std::move(place.error()));
    }
    lir::Place contents = *std::move(place);
    contents.chain.emplace_back(lir::DerefProjection{});
    return contents;
  }
  auto handle = WrapperOperand(block, wrapper);
  if (!handle) {
    return std::unexpected(std::move(handle.error()));
  }
  const std::optional<support::DereferenceReaches> reaches =
      wrapper_ty.DereferenceReaches();
  if (!reaches.has_value()) {
    return StorageAt(*std::move(handle));
  }
  switch (*reaches) {
    // Opening a reference, or the one driver of a net, lands on the value the
    // storage it stands for holds, which is what it states; which of the two
    // forms that storage is, is its own to answer, so every access through
    // this place is one of its operations rather than a load or a store of an
    // address.
    case support::DereferenceReaches::kStorage:
      return StorageAt(*std::move(handle));
    // Dereferencing a place designated within a write lands the write there.
    case support::DereferenceReaches::kLanding:
      return Land(
          *std::move(handle), unit_->TranslateType(wrapper_ty.ValueType()));
    // A write in progress into an object is dereferenced to that object, as
    // a guard is to what it guards; the library holds which object it is.
    case support::DereferenceReaches::kWrittenObject: {
      auto object = EmitCallTo(
          lir::BuiltinTarget{.fn = support::BuiltinFn::kWrittenObject},
          {*std::move(handle)},
          AddressType(unit_->TranslateType(wrapper_ty.ValueType())));
      if (!object) {
        return std::unexpected(std::move(object.error()));
      }
      return StorageAt(*std::move(object));
    }
  }
  throw InternalError("mir_to_lir: unknown dereference");
}

auto FunctionLowerer::ReferenceValue(
    const mir::ReferenceTarget& target, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  // What names storage is read by a read, which reads its place.
  const auto storage = [] -> diag::Result<lir::Operand> {
    throw InternalError(
        "mir_to_lir: a name of storage stands as a value outside a read -- "
        "please report this as a bug");
  };
  return std::visit(
      Overloaded{
          [&](const mir::LocalRef&) { return storage(); },
          [&](const mir::StaticVariableRef&) { return storage(); },
          [&](const mir::StaticPropertyRef&) { return storage(); },
          [&](const mir::ConstantRef& ref) -> diag::Result<lir::Operand> {
            return lir::Operand{lir::ConstantRef{
                .constant = UnitLowerer::TranslateConstant(ref.constant),
                .type = unit_->TranslateType(type)}};
          },
          [&](const mir::StaticDataRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a static datum is read whole, where only its "
                "address is ever taken -- please report this as a bug");
          },
          // Only data settled before the run names a body -- a class's
          // definition, a reaction's record -- and data is not a body.
          [&](const mir::FunctionRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads the address of a body -- please "
                "report this as a bug");
          },
          // Only a class's definition holds one, and a definition is data
          // rather than a body.
          [&](const mir::DispatchEntryRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads the entry of a method -- please "
                "report this as a bug");
          },
          // Only what the program states of a specialization holds one.
          [&](const mir::MethodRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads the code of a method by its name -- "
                "please report this as a bug");
          },
          [&](const mir::NamedStaticPropertyRef&) { return storage(); },
          [&](const mir::BringUpRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads the address of what brings a "
                "namespace up -- please report this as a bug");
          },
          [&](const mir::CreationRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads what creates a class's objects -- "
                "please report this as a bug");
          },
          [&](const mir::DestructorRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads what ends a class's objects -- "
                "please report this as a bug");
          },
          [&](const mir::DispatchTableRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads a class's table -- please report "
                "this as a bug");
          },
          [&](const mir::InterfaceTableRef&) -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body reads a class's table -- please report "
                "this as a bug");
          },
          [&](const mir::ExternalObjectEntryRef&)
              -> diag::Result<lir::Operand> {
            throw InternalError(
                "mir_to_lir: a body names another unit's entry as a value -- "
                "please report this as a bug");
          }},
      target);
}

auto FunctionLowerer::ReferencePlace(
    const mir::ReferenceTarget& target, mir::TypeId type)
    -> diag::Result<lir::Place> {
  // Storage no instance owns opens at its address, as does data a unit emits,
  // through which it is only read.
  const auto at_address = [&](lir::TypeId address) -> lir::Place {
    return StorageAt(
        lir::ConstOperand{
            .value = {lir::ConstantPointer{
                .to = unit_->ReferentOf(target, type)}},
            .type = address});
  };
  const auto read_only_address = [&] -> lir::TypeId {
    return unit_->Types().Intern(
        lir::Type{lir::PointerType{
            .pointee = unit_->TranslateType(type),
            .ownership = lir::PointerOwnership::kBorrowed,
            .mutability = support::Mutability::kReadOnly}});
  };
  return std::visit(
      Overloaded{
          [&](const mir::LocalRef& ref) -> diag::Result<lir::Place> {
            const std::optional<lir::LocalId> slot = locals_[ref.var.value];
            if (!slot.has_value()) {
              throw InternalError(
                  "mir_to_lir: a reference names a local variable before its "
                  "declaration gave it storage");
            }
            return LocalPlace(*slot);
          },
          // A variable of a unit's namespace is one cell for the whole program
          // that no instance holds, so it is reached by the symbol it links
          // under rather than through a receiver -- by the unit that owns it
          // exactly as by any other, since a namespace has no instance.
          [&](const mir::StaticVariableRef&) -> diag::Result<lir::Place> {
            return at_address(AddressType(unit_->TranslateType(type)));
          },
          // A cell a class owns rather than an object of it (LRM 8.9) is that
          // same one cell for the whole program, so it is reached the same way
          // and differs only in how far its name is qualified. The class the
          // reference names is the one that declares the cell, however the
          // source spelled it, so the symbol is settled without reading what
          // any other class holds.
          [&](const mir::StaticPropertyRef&) -> diag::Result<lir::Place> {
            return at_address(AddressType(unit_->TranslateType(type)));
          },
          [&](const mir::ConstantRef&) -> diag::Result<lir::Place> {
            return at_address(read_only_address());
          },
          // A static datum is data its definer emits, which the code naming it
          // only declares.
          [&](const mir::StaticDataRef&) -> diag::Result<lir::Place> {
            return at_address(read_only_address());
          },
          // A function is code the unit holds, not storage anything writes
          // through.
          [](const mir::FunctionRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a function");
          },
          [](const mir::DispatchEntryRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a function");
          },
          [](const mir::MethodRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a function");
          },
          [](const mir::NamedStaticPropertyRef&) -> diag::Result<lir::Place> {
            throw InternalError(
                "mir_to_lir: a body names the cell of a static property whose "
                "type it does not know -- please report this as a bug");
          },
          [](const mir::BringUpRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a function");
          },
          [](const mir::CreationRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a function");
          },
          [](const mir::DestructorRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a function");
          },
          [](const mir::DispatchTableRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a table");
          },
          [](const mir::InterfaceTableRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a table");
          },
          [](const mir::ExternalObjectEntryRef&) -> diag::Result<lir::Place> {
            NamesNoPlace("a function");
          }},
      target);
}

auto FunctionLowerer::LowerPlace(const mir::Block& block, mir::ExprId id)
    -> diag::Result<lir::Place> {
  const mir::Expr& expr = block.exprs.Get(id);
  const diag::ApplySpanId from(span_, expr.span);
  const auto names_no_place =
      [](std::string_view form) -> diag::Result<lir::Place> {
    NamesNoPlace(form);
  };
  diag::Result<lir::Place> lowered = std::visit(
      Overloaded{
          [&](const mir::ReferenceExpr& reference) -> diag::Result<lir::Place> {
            return ReferencePlace(reference.target, expr.type);
          },
          [&](const mir::FieldAccessExpr& field) -> diag::Result<lir::Place> {
            auto place = PlaceHolding(block, field.receiver);
            if (!place) {
              return std::unexpected(std::move(place.error()));
            }
            place->chain.push_back(FieldStep(field.field));
            return place;
          },
          [&](const mir::SliceExpr& slice) -> diag::Result<lir::Place> {
            if (slice.required_tag.has_value()) {
              throw InternalError(
                  "mir_to_lir: a member of a tagged union still owes its check "
                  "of the tag, which a legalized unit has stated -- please "
                  "report this as a bug");
            }
            auto start = LowerExpr(block, slice.start);
            if (!start) {
              return std::unexpected(std::move(start.error()));
            }
            auto place = SliceReceiverPlace(block, slice.receiver);
            if (!place) {
              return std::unexpected(std::move(place.error()));
            }
            place->chain.emplace_back(
                lir::SliceProjection{
                    .start = *std::move(start),
                    .part = unit_->TranslateType(expr.type)});
            return place;
          },
          [&](const mir::IndexExpr& element) -> diag::Result<lir::Place> {
            auto index = LowerExpr(block, element.index);
            if (!index) {
              return std::unexpected(std::move(index.error()));
            }
            auto place = PlaceHolding(block, element.receiver);
            if (!place) {
              return std::unexpected(std::move(place.error()));
            }
            place->chain.emplace_back(
                lir::IndexProjection{.index = *std::move(index)});
            return place;
          },
          // An element a reference into its whole reaches is a step of the
          // place the whole lies in, so the chain names every step a load
          // reaches through.
          [&](const mir::DerefExpr& deref) -> diag::Result<lir::Place> {
            if (const mir::CallExpr* element = ReferencedPartCall(block, id)) {
              return ElementPlace(block, *element);
            }
            return WrapperContentsPlace(block, deref.pointer);
          },
          // Every other form answers with a value rather than naming where one
          // is kept, so binding one would need storage holding that value
          // first, which is a form the source did not write.
          [&](const mir::StringLiteral&) {
            return names_no_place("a literal");
          },
          [&](const mir::NullLiteral&) { return names_no_place("a literal"); },
          [&](const mir::MachineBoolLiteral&) {
            return names_no_place("a literal");
          },
          [&](const mir::MachineIntLiteral&) {
            return names_no_place("a literal");
          },
          [&](const mir::FloatingLiteral&) {
            return names_no_place("a literal");
          },
          [&](const mir::UnaryExpr&) {
            return names_no_place("the result of an operator");
          },
          [&](const mir::BinaryExpr&) {
            return names_no_place("the result of an operator");
          },
          [&](const mir::CastExpr&) {
            return names_no_place("a converted value");
          },
          [&](const mir::ConditionalExpr&) {
            return names_no_place("a value a condition chooses");
          },
          [&](const mir::BlockExpr&) {
            return names_no_place("the value a sequence of steps settles");
          },
          [&](const mir::AssignExpr&) { return names_no_place("a write"); },
          [&](const mir::CallExpr&) {
            return names_no_place("a call's result");
          },
          [&](const mir::NewExpr&) {
            return names_no_place("the owner of storage just allocated");
          },
          [&](const mir::AddressOfExpr&) {
            return names_no_place("an address of storage");
          },
          [&](const mir::BorrowExpr&) {
            return names_no_place("a reference to storage");
          },
          [&](const mir::MoveExpr&) {
            return names_no_place("a value moved out of where it was kept");
          },
          [&](const mir::CopyExpr&) {
            return names_no_place("a value read out of a place");
          },
          [&](const mir::ClosureExpr&) {
            return names_no_place("an anonymous function");
          },
          [&](const mir::CompositeExpr&) {
            return names_no_place("a value composed of its parts");
          },
          [&](const mir::TaggedUnionExpr&) {
            return names_no_place("a union built holding a member");
          },
          [&](const mir::AwaitExpr&) {
            return names_no_place("the value an await settles");
          },
          [&](const mir::WaitExpr&) {
            return names_no_place("a wait, which yields nothing");
          },
          [&](const mir::DiscriminantExpr&) {
            return names_no_place("the member a tagged union holds");
          }},
      expr.data);
  return diag::WithFallbackSpan(std::move(lowered), span_);
}

auto FunctionLowerer::LowerRead(const mir::Block& block, mir::ExprId place)
    -> diag::Result<lir::Operand> {
  const lir::TypeId type = unit_->TranslateType(block.exprs.Get(place).type);
  if (unit_->Types().Get(type).IsAddressOnly()) {
    throw InternalError(
        "mir_to_lir: a value is read of a storage cell, which is reached only "
        "through its address");
  }
  // A parameter a thunk hands on as it was lent is the argument itself.
  if (const std::optional<mir::LocalId> local =
          mir::ReferencedLocal(block.exprs.Get(place).data)) {
    if (const auto lent = lent_on_.find(*local); lent != lent_on_.end()) {
      return lir::Use{.value = lent->second};
    }
  }
  auto named = LowerPlace(block, place);
  if (!named) {
    return std::unexpected(std::move(named.error()));
  }
  return Load(*std::move(named), type);
}

auto FunctionLowerer::LowerArgument(const mir::Block& block, mir::ExprId id)
    -> diag::Result<lir::Operand> {
  // The parameter's type decides. A parameter of an address-only type asks for
  // the storage itself -- a cell, a scope -- so the argument is where it lives,
  // not a reading of it. This is a fact about what the callee takes, not about
  // the expression that produced the place.
  const lir::TypeId type = unit_->TranslateType(block.exprs.Get(id).type);
  if (!unit_->Types().Get(type).IsAddressOnly()) {
    auto value = LowerExpr(block, id);
    if (!value) {
      return value;
    }
    return LendOrHandOn(*std::move(value));
  }
  auto place = LowerPlace(block, id);
  if (!place) {
    return std::unexpected(std::move(place.error()));
  }
  return AddressOf(*std::move(place), type);
}

auto FunctionLowerer::AddressOf(lir::Place place, lir::TypeId type)
    -> lir::Operand {
  return Emit(AddressType(type), lir::AddrOfInstr{.place = std::move(place)});
}

auto FunctionLowerer::LowerEachExpr(
    const mir::Block& block, std::span<const mir::ExprId> ids)
    -> diag::Result<std::vector<lir::Operand>> {
  std::vector<lir::Operand> operands;
  operands.reserve(ids.size());
  for (const mir::ExprId id : ids) {
    auto lowered = LowerExpr(block, id);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    operands.push_back(*std::move(lowered));
  }
  return operands;
}

auto FunctionLowerer::TakesItsReceiverByAddress(const mir::Callee& callee) const
    -> bool {
  const mir::CompilationUnit& mir_unit = unit_->Mir();
  const auto of_callable = [&](mir::CallableId callable) {
    const mir::CallableCode& code = mir_unit.callables.Get(callable).code;
    if (!code.receiver.has_value()) {
      return false;
    }
    const auto* pointer =
        mir_unit.types.Get(code.locals.Get(*code.receiver).type)
            .As<mir::PointerType>();
    return pointer != nullptr &&
           pointer->ownership == mir::PointerOwnership::kBorrowed;
  };
  return std::visit(
      Overloaded{
          [&](const mir::Direct& d) {
            return std::visit(
                Overloaded{
                    [&](const mir::CallableTarget& t) {
                      return of_callable(t.callable);
                    },
                    [](const support::BuiltinFn&) { return false; },
                    [](const mir::TypeOperationTarget&) { return false; },
                    [](const mir::ExternalBringUpTarget&) { return false; }},
                d.target);
          },
          [](const mir::Indirect&) { return false; },
          [](const mir::Construct&) { return false; },
          [](const mir::Virtual&) { return false; }},
      callee);
}

auto FunctionLowerer::LowerCallOperands(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId result)
    -> diag::Result<std::vector<lir::Operand>> {
  std::vector<lir::Operand> args;
  args.reserve(call.arguments.size() + 1);
  const auto lower_into = [&](mir::ExprId id) -> diag::Result<void> {
    auto lowered = LowerArgument(block, id);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    args.push_back(*std::move(lowered));
    return {};
  };
  // MIR names the object a call is entered on where it lies, or as a value it
  // read. A body whose receiver binding is a borrowed pointer -- an instance
  // method's `self`, a closure's, whose captures lie in it -- is handed the
  // object's address; an entry takes an object holding a value by that value,
  // so one named where it lies is read there, and storage with no value to
  // read is handed on by its address.
  if (const std::optional<mir::ExprId> receiver =
          mir::CalleeReceiver(call.callee)) {
    const auto by_address = [&] -> diag::Result<lir::Operand> {
      auto place = LowerPlace(block, *receiver);
      if (!place) {
        return std::unexpected(std::move(place.error()));
      }
      return AddressOf(
          *std::move(place),
          unit_->TranslateType(block.exprs.Get(*receiver).type));
    };
    auto lowered = [&] -> diag::Result<lir::Operand> {
      if (TakesItsReceiverByAddress(call.callee)) {
        return by_address();
      }
      if (mir::IsReadablePlace(
              unit_->Mir().types, block.exprs.Get(*receiver))) {
        return LowerRead(block, *receiver);
      }
      return LowerArgument(block, *receiver);
    }();
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    args.push_back(*std::move(lowered));
  }
  // An entry acting on an object -- called, or a constructor a construction
  // enters -- is handed whatever reaches it, and takes the object itself, so
  // that operand is opened the way an access's receiver is.
  std::span<const mir::ExprId> rest = call.arguments;
  if (const std::optional<support::BuiltinFn> fn =
          mir::CalleeBuiltinFn(unit_->Mir().types, call, result);
      fn.has_value() &&
      support::RuntimeEntryOf(*fn).acts_on_object_as.has_value()) {
    auto object = ObjectAddress(block, rest.front());
    if (!object) {
      return std::unexpected(std::move(object.error()));
    }
    args.push_back(*std::move(object));
    rest = rest.subspan(1);
  }
  for (const mir::ExprId argument : rest) {
    if (auto lowered = lower_into(argument); !lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
  }
  return args;
}

auto FunctionLowerer::ObjectAddress(
    const mir::Block& block, mir::ExprId reaches)
    -> diag::Result<lir::Operand> {
  auto part = WrapperContentsPlace(block, reaches);
  if (!part) {
    return std::unexpected(std::move(part.error()));
  }
  const lir::Operand reached = AddressOf(
      *std::move(part),
      unit_->TranslateType(
          mir::ObjectReachedThrough(
              unit_->Mir().types, block.exprs.Get(reaches).type)));
  // The library takes an object as the part every object starts with, which
  // lies where the object does whatever class it is reached as.
  return Emit(
      AddressType(unit_->Types().Intern(
          lir::Type{lir::LibraryType{
              .decl = support::LibraryDecl::kObjectRoot, .args = {}}})),
      lir::CastInstr{.operand = reached});
}

auto FunctionLowerer::LowerNew(
    const mir::Block& block, const mir::NewExpr& allocation, mir::TypeId owner)
    -> diag::Result<lir::Operand> {
  if (!allocation.initializer.has_value()) {
    const mir::TypeId allocated =
        *mir::AllocatedType(unit_->Mir().types, owner);
    if (unit_->Mir().types.Get(allocated).Is<mir::ObjectType>()) {
      auto created = EmitObjectCreation(unit_->TranslateType(allocated), owner);
      if (!created) return std::unexpected(std::move(created.error()));
      return created->held;
    }
    // Machine data allocated with no value is the storage alone, as C++'s
    // `new T` leaves a scalar or an array of scalars, so nothing is written
    // and nothing can raise before the owner holds it.
    return EmitCallTo(
        lir::ConstructTarget{},
        {AllocateStorage(unit_->TranslateType(allocated))},
        unit_->TranslateType(owner));
  }
  const mir::Expr& initializer = block.exprs.Get(*allocation.initializer);
  if (unit_->Mir().types.Get(initializer.type).Is<mir::ObjectType>()) {
    return LowerObjectNew(block, initializer, owner);
  }
  if (unit_->Mir()
          .types.Get(initializer.type)
          .IsDeclaredBy(support::LibraryDecl::kCell)) {
    return LowerCellNew(initializer, owner);
  }
  const lir::TypeId held = unit_->TranslateType(initializer.type);
  if (allocation.placement.has_value()) {
    return LowerPlacementNew(block, allocation, held);
  }
  // A value that has a value apart from where it lies is made in the storage
  // `operator new` allocates, as clang emits an initializer into it, so a way
  // out before it is made gives the storage back; only once it holds the value
  // is the owner made, as `std::unique_ptr` is given what a C++ `new` built.
  const lir::Operand storage = AllocateStorage(held);
  const std::size_t released_at = scopes_.size();
  OpenScope(ReleaseStorage{.storage = storage});
  if (auto made =
          LowerExprInto(block, *allocation.initializer, StorageAt(storage));
      !made) {
    return std::unexpected(std::move(made.error()));
  }
  PassEndAt(released_at);
  return EmitCallTo(
      lir::ConstructTarget{}, {storage}, unit_->TranslateType(owner));
}

auto FunctionLowerer::LowerPlacementNew(
    const mir::Block& block, const mir::NewExpr& allocation, lir::TypeId held)
    -> diag::Result<lir::Operand> {
  // The value is formed in what the allocation function answers, as clang
  // forms the initializer of a placement `operator new`. The function owns
  // that storage, so a way out before the value is made gives nothing back:
  // no deallocation function matches, as in C++.
  std::vector<lir::Operand> arguments;
  for (const mir::ExprId argument : allocation.placement->arguments) {
    auto lowered = LowerExpr(block, argument);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    arguments.push_back(*std::move(lowered));
  }
  // The reserved placement form is handed the address alone, as C++'s
  // `operator new(std::size_t, void*)` needs no more than where the value
  // goes; every other allocation function is told what it allocates for.
  const bool reserved = support::PlacesAtItsArgument(
      support::RuntimeEntryOf(allocation.placement->allocate).declaration);
  auto storage =
      reserved ? EmitCallTo(
                     lir::BuiltinTarget{.fn = allocation.placement->allocate},
                     std::move(arguments), AddressType(held))
               : Allocated(allocation, std::move(arguments), held);
  if (!storage) {
    return storage;
  }
  if (auto made =
          LowerExprInto(block, *allocation.initializer, StorageAt(*storage));
      !made) {
    return std::unexpected(std::move(made.error()));
  }
  return storage;
}

auto FunctionLowerer::Allocated(
    const mir::NewExpr& allocation, std::vector<lir::Operand> arguments,
    lir::TypeId held) -> diag::Result<lir::Operand> {
  // The placement's arguments, then the size and the alignment a value of
  // `held` is laid out at, as the entry declares them and as clang hands them
  // to a placement `operator new`.
  const lir::TypeId number =
      unit_->TranslateType(unit_->Mir().builtins.machine_int64);
  for (const lir::LayoutConst::Measure measure :
       {lir::LayoutConst::Measure::kSize,
        lir::LayoutConst::Measure::kAlignment}) {
    arguments.emplace_back(
        lir::LayoutConst{.of = held, .measure = measure, .type = number});
  }
  return EmitCallTo(
      lir::BuiltinTarget{.fn = allocation.placement->allocate},
      std::move(arguments), AddressType(held));
}

auto FunctionLowerer::AllocateStorage(lir::TypeId held) -> lir::Operand {
  return Emit(
      AddressType(held),
      lir::CallInstr{
          .target =
              lir::DynamicStorageTarget{
                  .op = lir::DynamicStorageTarget::Op::kAllocate},
          .args = {}});
}

auto FunctionLowerer::LowerCellNew(
    const mir::Expr& initializer, mir::TypeId owner)
    -> diag::Result<lir::Operand> {
  // A cell has no value apart from where it lies, as an object has none, so
  // it is built in the storage allocated for it rather than made and put in.
  const auto* construction = std::get_if<mir::CallExpr>(&initializer.data);
  if (construction == nullptr ||
      !std::holds_alternative<mir::Construct>(construction->callee) ||
      !construction->arguments.empty()) {
    throw InternalError(
        "mir_to_lir: a cell is made of an initializer, where one is made only "
        "empty, as a variable is declared");
  }
  const lir::Operand storage =
      AllocateStorage(unit_->TranslateType(initializer.type));
  Emit(
      unit_->TranslateType(unit_->Mir().builtins.void_type),
      lir::CallInstr{.target = lir::BuildCellTarget{}, .args = {storage}});
  return EmitCallTo(
      lir::ConstructTarget{}, {storage}, unit_->TranslateType(owner));
}

auto FunctionLowerer::EmitObjectCreation(
    lir::TypeId object_type, mir::TypeId owner) -> diag::Result<CreatedObject> {
  const lir::Operand storage = Emit(
      AddressType(object_type),
      lir::CallInstr{
          .target = lir::CreationTarget{.cls = object_type}, .args = {}});
  auto held = EmitCallTo(
      lir::ConstructTarget{}, {storage}, unit_->TranslateType(owner));
  if (!held) return std::unexpected(std::move(held.error()));
  return CreatedObject{.storage = storage, .held = *held};
}

auto FunctionLowerer::LowerObjectNew(
    const mir::Block& block, const mir::Expr& initializer, mir::TypeId owner)
    -> diag::Result<lir::Operand> {
  // An object has no value apart from where it lies, so its initializer is its
  // construction, which carries every argument its constructor takes.
  const auto* construction = std::get_if<mir::CallExpr>(&initializer.data);
  if (construction == nullptr ||
      !std::holds_alternative<mir::Construct>(construction->callee)) {
    throw InternalError(
        "mir_to_lir: an object is initialized by something other than its "
        "constructor");
  }
  // The arguments come first, so a way out while they are evaluated owes
  // nothing for an object.
  std::vector<lir::Operand> arguments;
  arguments.reserve(construction->arguments.size());
  for (const mir::ExprId argument : construction->arguments) {
    auto lowered = LowerArgument(block, argument);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    arguments.push_back(*std::move(lowered));
  }
  // The object is then created whole -- every member of every class it is
  // built of, and its class -- which runs none of the design's
  // code, and its creator holds it from there. A construction left partway
  // ends that hold as any value this body owns is ended, and the object goes
  // on existing while anything else refers to it (LRM 8.29).
  auto created =
      EmitObjectCreation(unit_->TranslateType(initializer.type), owner);
  if (!created) return std::unexpected(std::move(created.error()));
  auto constructed = EnterConstructor(
      mir::ClassOfObject(unit_->Mir().types, initializer.type),
      created->storage, std::move(arguments));
  if (!constructed) {
    return std::unexpected(std::move(constructed.error()));
  }
  return created->held;
}

auto FunctionLowerer::EnterConstructor(
    mir::ClassId cls, const lir::Operand& object,
    std::vector<lir::Operand> arguments) -> diag::Result<void> {
  const EnteredConstructor constructor = ConstructorOf(cls);
  // The object leads its arguments the way a receiver leads any body's
  // parameters, and what built it names it rather than being it, so opening
  // that is what reaches the storage the body runs on.
  arguments.insert(
      arguments.begin(),
      Emit(
          AddressType(constructor.object_type),
          lir::AddrOfInstr{
              .place = lir::Place{
                  .base = object,
                  .chain = {lir::Projection{lir::DerefProjection{}}}}}));
  auto entered = EmitCallTo(
      constructor.callee, std::move(arguments),
      unit_->TranslateType(unit_->Mir().builtins.void_type));
  if (!entered) {
    return std::unexpected(std::move(entered.error()));
  }
  return {};
}

auto FunctionLowerer::LowerReferenceBind(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  // A reference is built over the one storage it binds, so the operand count is
  // the construction's own; a call that does not match it is a producer that
  // built the wrong shape.
  if (call.arguments.size() != 1) {
    throw InternalError(
        "mir_to_lir: a reference is built over exactly one referent");
  }
  // What a reference binds and what a store descends into are the same
  // storage, so one answer serves both, and a referent that names no storage
  // meets its refusal where naming is decided.
  auto referent = LowerPlace(block, call.arguments[0]);
  if (!referent) {
    return std::unexpected(std::move(referent.error()));
  }
  return Emit(
      unit_->TranslateType(type),
      lir::AddrOfInstr{.place = *std::move(referent)});
}

auto FunctionLowerer::LowerReferenceIntoReceiver(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  auto place = ElementPlace(block, call);
  if (!place) {
    return std::unexpected(std::move(place.error()));
  }
  return Emit(
      unit_->TranslateType(type), lir::AddrOfInstr{.place = *std::move(place)});
}

auto FunctionLowerer::LowerReferenceToContents(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  const std::optional<mir::ExprId> wrapper = mir::CalleeReceiver(call.callee);
  if (!wrapper.has_value()) {
    throw InternalError(
        "mir_to_lir: what a wrapper holds is asked of a wrapper, and this call "
        "names none -- please report this as a bug");
  }
  auto contents = WrapperContentsPlace(block, *wrapper);
  if (!contents) {
    return std::unexpected(std::move(contents.error()));
  }
  return Emit(
      unit_->TranslateType(type),
      lir::AddrOfInstr{.place = *std::move(contents)});
}

auto FunctionLowerer::LowerPropertyReference(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  const auto& direct = std::get<mir::Direct>(call.callee);
  if (call.arguments.size() != 1 || !direct.part.has_value()) {
    throw InternalError(
        "mir_to_lir: a reference to a property is a step taken on its object, "
        "naming the property -- please report this as a bug");
  }
  const mir::FieldRef property = std::visit(
      Overloaded{
          [](base::ComponentIndex) -> mir::FieldRef {
            throw InternalError(
                "mir_to_lir: a reference to a property names a property, and "
                "this one names a position -- please report this as a bug");
          },
          [](const mir::ClassFieldTarget& t) -> mir::FieldRef { return t; },
          [](const mir::TagCheckedMemberTarget&) -> mir::FieldRef {
            throw InternalError(
                "mir_to_lir: a reference to a property names a property, and "
                "this one names a member of a tagged union -- please report "
                "this as a bug");
          }},
      *direct.part);
  // The object is reached once, as every entry acting on an object reaches it,
  // and both what holds the storage and where the storage is are read off it,
  // the way a member access reaches its storage through its receiver.
  auto args = LowerCallOperands(block, call, type);
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  const lir::TypeId value =
      unit_->TranslateType(unit_->Mir().types.Get(type).ValueType());
  args->push_back(AddressOf(
      lir::Place{
          .base = args->front(),
          .chain =
              {lir::Projection{lir::DerefProjection{}}, FieldStep(property)}},
      value));
  return EmitCallTo(
      lir::BuiltinTarget{.fn = support::BuiltinFn::kReferProperty},
      *std::move(args), unit_->TranslateType(type));
}

auto FunctionLowerer::LowerRunTimeClassRead(
    const mir::Block& block, const mir::CallExpr& call,
    const RunTimeClassRead& read, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  auto args = LowerCallOperands(block, call, type);
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  lir::Place place = StorageAt(args->front());
  place.chain.emplace_back(lir::ComponentProjection{.index = read.member});
  std::visit(
      Overloaded{
          [&](const RunTimeClassRead::Pointed&) {
            place.chain.emplace_back(lir::DerefProjection{});
          },
          [&](const RunTimeClassRead::Entry& entry) {
            place.chain.emplace_back(
                lir::IndexProjection{.index = args->at(1)});
            if (entry.part.has_value()) {
              place.chain.emplace_back(
                  lir::ComponentProjection{.index = *entry.part});
            }
          }},
      read.from);
  const lir::TypeId held = lir::PlaceType(unit_->Lir(), fn_, place);
  const lir::TypeId read_as = unit_->TranslateType(type);
  lir::Operand value = Load(std::move(place), held);
  if (held == read_as) {
    return value;
  }
  return Emit(read_as, lir::CastInstr{.operand = std::move(value)});
}

auto FunctionLowerer::LowerCallInto(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId type,
    const lir::Destination& destination) -> diag::Result<void> {
  using Lowered = diag::Result<void>;
  // The forms below answer with something other than the value a call makes,
  // which is then put where it goes.
  const auto settled = [&](diag::Result<lir::Operand> value) -> Lowered {
    if (!value) {
      return std::unexpected(std::move(value.error()));
    }
    AssignFrom(destination, *std::move(value));
    return {};
  };

  // A method that changes the object it is applied to changes it where it
  // lies, which is a question of where the receiver is.
  if (const auto fn = mir::DirectBuiltinFn(call);
      fn.has_value() && support::RuntimeEntryOf(*fn).mutates_receiver) {
    return settled(LowerMutatingCall(block, call, type));
  }

  // A run of elements written over within a write in progress is the array
  // type's own run write, called on the part the designation answers, which
  // then tells the write what moved.
  if (const auto* direct = std::get_if<mir::Direct>(&call.callee);
      direct != nullptr) {
    if (const mir::TypeOperationTarget* run =
            mir::RunWrittenOnDesignation(unit_->Mir(), block, *direct);
        run != nullptr) {
      return settled(LowerRunWrittenOnDesignation(block, call, *run, type));
    }
  }

  if (mir::AnswersReferenceIntoReceiver(call)) {
    return settled(LowerReferenceIntoReceiver(block, call, type));
  }
  if (AnswersReferenceToContents(call)) {
    return settled(LowerReferenceToContents(block, call, type));
  }

  // A reference is the address of the storage it binds, so building one is the
  // ordinary address-of over the referent's place; which kind of storage that
  // is, is the reference's own to carry.
  if (mir::BindsReference(unit_->Mir().types, call, type)) {
    return settled(LowerReferenceBind(block, call, type));
  }

  if (const auto fn = mir::DirectBuiltinFn(call); fn.has_value()) {
    // A closure made one of no known type is the one value read as another
    // type: this target's closure opens with its vtable pointer, so the address
    // it lies at is the erased closure's too, as a C++ object's is its first
    // base's.
    if (*fn == support::BuiltinFn::kUnsize) {
      return settled(LowerReadAsAnother(block, call.arguments.front(), type));
    }
    // A value taken out of storage is read where it lies, as a move out of a
    // local is, and owned by what was read from then on, so whatever takes it
    // takes it whole rather than copying it; the storage owes no end, which is
    // what leaving it holding no value means.
    if (*fn == support::BuiltinFn::kPtrRead) {
      auto storage = LowerExpr(block, call.arguments.front());
      if (!storage) {
        return std::unexpected(std::move(storage.error()));
      }
      const lir::TypeId taken_type = unit_->TranslateType(type);
      lir::Operand taken = Load(StorageAt(*std::move(storage)), taken_type);
      if (NeedsEnd(taken_type)) {
        OpenScope(EndValue{.value = std::get<lir::Use>(taken).value});
      }
      return settled(std::move(taken));
    }
    if (*fn == support::BuiltinFn::kReferProperty) {
      return settled(LowerPropertyReference(block, call, type));
    }
    // What a run-time class holds is read where it lies, as clang reads it
    // through an accessor whose definition it sees.
    if (const auto read = RunTimeClassReadOf(*fn); read.has_value()) {
      return settled(LowerRunTimeClassRead(block, call, *read, type));
    }
    // A foreign caller cannot be parked, so the entry point it reached drives
    // the body to its end where it stands instead of waiting for it (LRM 35.8).
    if (*fn == support::BuiltinFn::kRunExportedTaskToCompletion) {
      return settled(LowerDriveToCompletion(block, call, type));
    }
    if (*fn == support::BuiltinFn::kTakeDepartureIfDue) {
      auto checked = TakeDepartureIfDue();
      if (!checked) {
        return std::unexpected(std::move(checked.error()));
      }
      // The gate answers nothing.
      return settled(VoidValue());
    }
  }

  auto args = LowerCallOperands(block, call, type);
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  auto target = LowerCallTarget(block, call.callee);
  if (!target) {
    return std::unexpected(std::move(target.error()));
  }
  return CallInto(*std::move(target), *std::move(args), destination);
}

auto FunctionLowerer::LowerDriveToCompletion(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  // The execution is this body's until the value it completed with is taken,
  // as a driver of a C++ coroutine keeps the task it drives.
  auto execution = LowerExpr(block, call.arguments.front());
  if (!execution) {
    return execution;
  }
  auto drove = EmitCallTo(
      lir::BuiltinTarget{
          .fn = support::BuiltinFn::kRunExportedTaskToCompletion},
      {*execution}, unit_->TranslateType(unit_->Mir().builtins.void_type));
  if (!drove) {
    return std::unexpected(std::move(drove.error()));
  }
  return AwaitResume(*execution, type);
}

auto FunctionLowerer::AwaitResume(
    const lir::Operand& execution, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  // Whatever left the awaited body other than its return is raised again here,
  // as a C++ awaiter's `await_resume` raises what left the task, so this is a
  // point this execution can leave from. A departure owed to this body while
  // the awaited one ran left that one too, since it runs in this body's thread
  // and inside every target this body is, so nothing further is asked here. A
  // body that returned leaves its value in its promise, which is read where it
  // lies.
  const lir::TypeId payload = unit_->TranslateType(type);
  const lir::TypeId void_type =
      unit_->TranslateType(unit_->Mir().builtins.void_type);
  const bool answers = payload != void_type;
  auto resumed = EmitCallTo(
      lir::CoroutineTarget{.op = lir::CoroutineTarget::Op::kAwaitResume},
      {execution}, answers ? AddressType(payload) : void_type);
  if (!resumed) {
    return resumed;
  }
  // Taken as a move out of a return place is: what takes the value owns its
  // end, and the promise, whose end does not end it, is left with nothing to
  // end.
  std::optional<lir::Operand> taken;
  if (answers) {
    taken = Load(
        lir::Place{
            .base = *std::move(resumed),
            .chain = {lir::Projection{lir::DerefProjection{}}}},
        payload);
    if (NeedsEnd(payload)) {
      OpenScope(EndValue{.value = std::get<lir::Use>(*taken).value});
    }
  }
  return taken.value_or(VoidValue());
}

auto FunctionLowerer::EmitCallTo(
    lir::CallTarget target, std::vector<lir::Operand> args,
    lir::TypeId result_type) -> diag::Result<lir::Operand> {
  const lir::LocalId result = NewTransient(result_type);
  auto called = CallInto(
      std::move(target), std::move(args), lir::Transient{.value = result});
  if (!called) {
    return std::unexpected(std::move(called.error()));
  }
  return lir::Use{.value = result};
}

auto FunctionLowerer::CallInto(
    lir::CallTarget target, std::vector<lir::Operand> args,
    lir::Destination destination) -> diag::Result<void> {
  // A call answering with where a value lies rather than with a value it made
  // puts it in storage only as a value of the storage's own, copied in, as any
  // read does.
  if (const auto* place = std::get_if<lir::Place>(&destination);
      place != nullptr && !lir::CallMakesValue(target)) {
    const lir::LocalId answer =
        NewTransient(lir::PlaceType(unit_->Lir(), fn_, *place));
    auto called = CallInto(
        std::move(target), std::move(args), lir::Transient{.value = answer});
    if (!called) {
      return called;
    }
    AssignFrom(std::move(destination), lir::Use{.value = answer});
    return {};
  }
  const bool returns = lir::CallReturns(target);
  const bool makes_value = lir::CallMakesValue(target);
  // The bytes the value goes in are in use from before the call, so unwinding
  // out of it ends them too, and the value exists only once it returned.
  ScheduleStorageDead(
      destination, lir::LocalHolding(unit_->Lir(), fn_, destination, target));
  std::optional<lir::BlockId> unwind;
  if (lir::CallCanUnwind(
          unit_->Lir(), target,
          lir::DestinationType(unit_->Lir(), fn_, destination))) {
    auto here = UnwindDestinationHere();
    if (!here) {
      return std::unexpected(std::move(here.error()));
    }
    unwind = *here;
  }
  lir::CallInstr call{.target = std::move(target), .args = std::move(args)};
  if (unwind.has_value()) {
    EmitInvoke(std::move(call), destination, *unwind);
  } else {
    EmitStatement(
        lir::AssignInstr{.destination = destination, .value = std::move(call)});
  }
  ScheduleEndValue(destination, makes_value);
  // Nothing comes back to the point the call returns to, so whatever the
  // source wrote after the call is never reached and has no lowering.
  if (!returns) {
    Terminate(lir::UnreachableTerm{});
  }
  return {};
}

auto FunctionLowerer::LowerCoroutineAwait(
    const mir::Block& block, const mir::AwaitExpr& await, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  // The awaited execution is this body's until the value it completed with is
  // taken, as the temporary a C++ `co_await` names lasts to the end of its
  // full-expression, and its end destroys the awaited frame -- on unwinding,
  // and where this body is ended at the wait, too.
  auto execution = LowerExpr(block, await.execution);
  if (!execution) {
    return execution;
  }
  // Handing the thread over runs the awaited body at once (LRM 13.3), so one
  // that consumes no time has already settled when control comes back and
  // there is nothing left to wait for; the answer says which of the two
  // happened. This body is the one awaiting, handed over by its promise.
  auto awaited = EmitCallTo(
      lir::CoroutineTarget{.op = lir::CoroutineTarget::Op::kAwaitSuspend},
      {Promise(), *execution}, unit_->MachineBoolType());
  if (!awaited) {
    return awaited;
  }
  auto suspended = SuspendIf(*std::move(awaited));
  if (!suspended) {
    return std::unexpected(std::move(suspended.error()));
  }
  return AwaitResume(*execution, type);
}

auto FunctionLowerer::LowerAssign(
    const mir::Block& block, const mir::AssignExpr& assign)
    -> diag::Result<lir::Operand> {
  auto place = LowerPlace(block, assign.target);
  if (!place) {
    return std::unexpected(std::move(place.error()));
  }
  auto value = LowerExpr(block, assign.value);
  if (!value) {
    return std::unexpected(std::move(value.error()));
  }
  return Store(
      *std::move(place), *std::move(value), block.exprs.Get(assign.value).type);
}

auto FunctionLowerer::SliceReceiverPlace(
    const mir::Block& block, mir::ExprId receiver) -> diag::Result<lir::Place> {
  if (!unit_->Mir()
           .types.Get(block.exprs.Get(receiver).type)
           .DereferencesToLanding()) {
    return PlaceHolding(block, receiver);
  }
  auto designation = WrapperOperand(block, receiver);
  if (!designation) {
    return std::unexpected(std::move(designation.error()));
  }
  return lir::Place{
      .base = *std::move(designation),
      .chain = {lir::Projection{lir::DerefProjection{}}}};
}

auto FunctionLowerer::LowerRunWrittenOnDesignation(
    const mir::Block& block, const mir::CallExpr& call,
    const mir::TypeOperationTarget& target, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  const mir::ExprId receiver = *mir::CalleeReceiver(call.callee);
  const mir::TypeId value =
      unit_->Mir().types.Get(block.exprs.Get(receiver).type).ValueType();
  auto designation = WrapperOperand(block, receiver);
  if (!designation) {
    return std::unexpected(std::move(designation.error()));
  }
  std::vector<lir::Operand> operands;
  for (const mir::ExprId argument : call.arguments) {
    auto lowered = LowerArgument(block, argument);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    operands.push_back(*std::move(lowered));
  }
  // The part is told the run written next, by the operands the operation
  // declares bound it, each taken by reference: where it starts, and how many
  // elements it writes from there. The declaration numbers the array the
  // operation acts on first, and the designation stands for it here. A queue's
  // slice is written into a queue, whose size the write may change, so the
  // write keeps the whole queue and reads no count.
  const std::optional<support::WrittenRun> run =
      support::WrittenRunOf(target.answers);
  if (!run.has_value()) {
    throw InternalError(
        "mir_to_lir: an operation taken on a designation declares the run it "
        "writes -- please report this as a bug");
  }
  const auto operand_at = [&](std::size_t declared) -> const lir::Operand& {
    return operands.at(declared - 1);
  };
  const lir::Operand first = Load(
      StorageAt(operand_at(run->first_at)),
      unit_->TranslateType(mir::PositionType(unit_->Mir().types)));
  const lir::TypeId machine =
      unit_->TranslateType(unit_->Mir().builtins.machine_int64);
  const auto count_of = [&](std::uint64_t count) -> lir::Operand {
    return lir::ConstOperand{
        .value = {lir::ConstantInt{.value = static_cast<std::int64_t>(count)}},
        .type = machine};
  };
  const lir::Operand count = std::visit(
      Overloaded{
          [&](const support::RunCountedBy& by) {
            return Load(StorageAt(operand_at(by.operand)), machine);
          },
          [&](const support::RunOfItsType&) {
            return count_of(unit_->Mir()
                                .types.Get(target.arguments.front())
                                .Get<mir::UnpackedArrayType>()
                                .count);
          },
          [&](const support::RunBetweenPositions&) { return count_of(0); }},
      run->count);
  const lir::TypeId part_type = unit_->TranslateType(unit_->Mir().types.Intern(
      mir::Type{mir::ReferenceType{
          .referent = value, .mutability = support::Mutability::kMutable}}));
  auto part = EmitCallTo(
      lir::OpenWriteTarget{
          .op = lir::OpenWriteTarget::Op::kDesignated,
          .value = unit_->TranslateType(value)},
      {*designation, first, count}, part_type);
  if (!part) {
    return std::unexpected(std::move(part.error()));
  }
  std::vector<lir::Operand> args{*std::move(part)};
  args.insert(args.end(), operands.begin(), operands.end());
  const lir::TypeId changed_type = unit_->TranslateType(type);
  auto changed = EmitCallTo(
      lir::FunctionTarget{.function = unit_->TypeOperationFunction(target)},
      std::move(args), changed_type);
  if (!changed) {
    return std::unexpected(std::move(changed.error()));
  }
  // The write is told the positions the run write answers it changed, read
  // out of that answer.
  const lir::LocalId held = HeldInSlot(*changed, changed_type);
  const lir::TypeId position =
      unit_->TranslateType(mir::PositionType(unit_->Mir().types));
  const auto bound = [&](std::uint32_t at) {
    lir::Place place = LocalPlace(held);
    place.chain.emplace_back(
        lir::ComponentProjection{.index = base::ComponentIndex{at}});
    return Load(std::move(place), position);
  };
  auto told = EmitCallTo(
      lir::OpenWriteTarget{
          .op = lir::OpenWriteTarget::Op::kMoved,
          .value = unit_->TranslateType(value)},
      {*designation, bound(0), bound(1)},
      unit_->TranslateType(unit_->Mir().builtins.void_type));
  if (!told) {
    return std::unexpected(std::move(told.error()));
  }
  return Load(LocalPlace(held), changed_type);
}

auto FunctionLowerer::LowerMutatingCall(
    const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  const std::optional<mir::ExprId> receiver = mir::CalleeReceiver(call.callee);
  if (!receiver.has_value()) {
    throw InternalError(
        "mir_to_lir: a method that updates what it is applied to names that "
        "object, and this call names none -- please report this as a bug");
  }
  auto target = LowerCallTarget(block, call.callee);
  if (!target) {
    return std::unexpected(std::move(target.error()));
  }
  // The entry changes the object it is handed where it lies, and answers with
  // whatever result of its own the method states (LRM 7.10.2.4).
  const auto apply = [&](lir::Operand object) -> diag::Result<lir::Operand> {
    std::vector<lir::Operand> args;
    args.reserve(call.arguments.size() + 1);
    args.push_back(std::move(object));
    for (const mir::ExprId argument : call.arguments) {
      auto arg = LowerArgument(block, argument);
      if (!arg) {
        return std::unexpected(std::move(arg.error()));
      }
      args.push_back(*std::move(arg));
    }
    return EmitCallTo(*target, std::move(args), unit_->TranslateType(type));
  };

  // A value a write in progress designates is changed only by its own type's
  // run write, which is called on the designation as that type's operation.
  if (unit_->Mir()
          .types.Get(block.exprs.Get(*receiver).type)
          .DereferencesToLanding()) {
    throw InternalError(
        "mir_to_lir: what a write in progress designates is changed only by "
        "its type's own run write -- please report this as a bug");
  }
  // The receiver is storage, changed where it lies.
  auto place = LowerPlace(block, *receiver);
  if (!place) {
    return std::unexpected(std::move(place.error()));
  }
  return apply(Load(
      *std::move(place),
      unit_->TranslateType(block.exprs.Get(*receiver).type)));
}

// A way out taken while the value is being made owes the slot's value nothing,
// and the value read out of it is owned by whatever takes it.
auto FunctionLowerer::LowerAsTemp(
    const mir::Block& block, mir::ExprId id, lir::TypeId type)
    -> diag::Result<lir::Operand> {
  const lir::LocalId slot = NewLiveSlot(type);
  if (auto made = LowerExprInto(block, id, LocalPlace(slot)); !made) {
    return std::unexpected(std::move(made.error()));
  }
  const lir::Operand moved = Load(LocalPlace(slot), type);
  if (NeedsEnd(type)) {
    OpenScope(EndValue{.value = std::get<lir::Use>(moved).value});
  }
  return moved;
}

auto FunctionLowerer::IsMadeInPlace(
    const mir::Block& block, std::span<const mir::ExprId> parts,
    lir::TypeId built) const -> bool {
  if (!std::holds_alternative<lir::TrivialStep>(
          lir::StepOf(unit_->Lir(), built, support::ValueStep::kCopy))) {
    return true;
  }
  return !std::ranges::all_of(parts, [&](mir::ExprId part) {
    const mir::ExprData& data = block.exprs.Get(part).data;
    return mir::NamesAConstant(data) ||
           std::holds_alternative<mir::FloatingLiteral>(data);
  });
}

auto FunctionLowerer::MakeParts(
    const mir::Block& block, const mir::Expr& whole,
    std::span<const PartInit> parts) -> diag::Result<void> {
  const bool each_is_an_evaluation =
      mir::BuildsFromParts(unit_->Mir().types, whole);
  std::vector<std::size_t> ends;
  for (const PartInit& part : parts) {
    const std::size_t depth = scopes_.size();
    if (auto made = LowerExprInto(block, part.value, part.into); !made) {
      return made;
    }
    if (each_is_an_evaluation) {
      if (auto closed = CloseExtent(depth); !closed) {
        return closed;
      }
    }
    if (NeedsEnd(lir::PlaceType(unit_->Lir(), fn_, part.into))) {
      ends.push_back(scopes_.size());
      OpenScope(EndValueAt{.place = part.into});
    }
  }
  // The whole is complete, so its own end is what ends each part. The first is
  // passed on first, since passing one on makes every scope inside it find its
  // ways out afresh, which the later ones then have not to do.
  std::ranges::for_each(ends, [&](std::size_t end) { PassEndAt(end); });
  return {};
}

// A product's components and an array's elements each lie where the type places
// them, at the position the part is listed at.
auto FunctionLowerer::LowerCompositeInto(
    const mir::Block& block, const mir::Expr& whole,
    const mir::CompositeExpr& composite, const lir::Place& destination)
    -> diag::Result<void> {
  std::vector<PartInit> parts;
  parts.reserve(composite.parts.size());
  for (std::size_t i = 0; i < composite.parts.size(); ++i) {
    lir::Place component = destination;
    component.chain.emplace_back(
        lir::ComponentProjection{
            .index =
                base::ComponentIndex{.value = static_cast<std::uint32_t>(i)}});
    parts.push_back(
        PartInit{.value = composite.parts[i], .into = std::move(component)});
  }
  return MakeParts(block, whole, parts);
}

// The tag comes first, then the member is made at the start of the storage.
auto FunctionLowerer::LowerTaggedUnionInto(
    const mir::Block& block, const mir::Expr& whole,
    const mir::TaggedUnionExpr& built, const lir::Place& destination)
    -> diag::Result<void> {
  EmitStatement(
      lir::SetDiscriminantInstr{.place = destination, .member = built.member});
  lir::Place member = destination;
  member.chain.emplace_back(lir::ComponentProjection{.index = built.member});
  const std::array<PartInit, 1> parts{
      PartInit{.value = built.value, .into = std::move(member)}};
  return MakeParts(block, whole, parts);
}

// The closure is given its vtable first, as a constructor stores its class's
// before any member, and then each capture is made where it lies, in the order
// its declaration lists them, as a braced initializer makes its members.
auto FunctionLowerer::LowerClosureInto(
    const mir::Block& block, const mir::Expr& whole,
    const mir::ClosureExpr& closure, const lir::Place& destination)
    -> diag::Result<void> {
  const mir::ClosureDecl& decl = unit_->Mir().GetClosure(closure.closure);
  if (closure.field_inits.size() != decl.field_order.size()) {
    throw InternalError(
        "mir_to_lir: closure construction does not initialize every capture");
  }
  EmitStatement(lir::SetClosureVTableInstr{.place = destination});
  std::vector<PartInit> parts;
  parts.reserve(decl.field_order.size());
  for (const mir::FieldId field : decl.field_order) {
    const auto init =
        std::ranges::find(closure.field_inits, field, &mir::FieldInit::target);
    if (init == closure.field_inits.end()) {
      throw InternalError(
          "mir_to_lir: closure construction does not initialize a capture");
    }
    lir::Place capture = destination;
    capture.chain.push_back(FieldStep(
        mir::ClosureFieldTarget{.owner = closure.closure, .slot = field}));
    parts.push_back(PartInit{.value = init->value, .into = std::move(capture)});
  }
  return MakeParts(block, whole, parts);
}

// The arms are evaluated only on the path that selects them, so the result is
// written through on two paths: it is storage, not a transient. Each arm is
// made into that storage, as clang evaluates both arms of an aggregate
// conditional into its destination, and is an extent of its own -- what it
// made ends before the paths rejoin.
auto FunctionLowerer::LowerConditionalInto(
    const mir::Block& block, const mir::ConditionalExpr& cond,
    const lir::Place& destination) -> diag::Result<void> {
  auto condition = LowerCondition(block, cond.condition);
  if (!condition) {
    return std::unexpected(std::move(condition.error()));
  }
  const lir::BlockId then_id = NewBlock();
  const lir::BlockId else_id = NewBlock();
  const lir::BlockId merge_id = NewBlock();
  Terminate(
      lir::CondBranchTerm{
          .condition = *std::move(condition),
          .if_true = then_id,
          .if_false = else_id});

  const auto arm = [&](lir::BlockId id,
                       mir::ExprId value) -> diag::Result<void> {
    SetCurrent(id);
    const std::size_t depth = scopes_.size();
    if (auto made = LowerExprInto(block, value, destination); !made) {
      return made;
    }
    auto closed = CloseExtent(depth);
    if (!closed) {
      return closed;
    }
    Terminate(lir::BranchTerm{.target = merge_id});
    return {};
  };
  if (auto then_arm = arm(then_id, cond.then_value); !then_arm) {
    return then_arm;
  }
  if (auto else_arm = arm(else_id, cond.else_value); !else_arm) {
    return else_arm;
  }
  SetCurrent(merge_id);
  return {};
}

auto FunctionLowerer::LowerExpr(const mir::Block& block, mir::ExprId id)
    -> diag::Result<lir::Operand> {
  const mir::Expr& expr = block.exprs.Get(id);
  const diag::ApplySpanId from(span_, expr.span);
  const mir::TypeId type = expr.type;
  using Lowered = diag::Result<lir::Operand>;
  // A form computed by one step of its own computes it into a transient.
  const auto computed = [&] -> Lowered {
    auto value = LowerRvalue(block, id);
    if (!value) {
      return std::unexpected(std::move(value.error()));
    }
    return Emit(value->type, std::move(value->value));
  };
  // A place stands as a value only under a read, which is where it is read.
  const auto placed = [&] -> Lowered {
    throw InternalError(
        "mir_to_lir: a place stands as a value outside a read -- please "
        "report this as a bug");
  };
  const auto constant = [&](lir::Constant value) -> Lowered {
    return lir::Operand{lir::ConstOperand{
        .value = std::move(value), .type = unit_->TranslateType(type)}};
  };
  Lowered lowered = std::visit(
      Overloaded{
          [&](const mir::StringLiteral& lit) -> Lowered {
            return constant({lir::ConstantPointer{
                .to = lir::TextReferent{.text = lit.value}}});
          },
          [&](const mir::FloatingLiteral& lit) -> Lowered {
            return constant({lir::ConstantFloating{.value = lit.value}});
          },
          [&](const mir::NullLiteral&) -> Lowered {
            return constant({lir::ConstantNull{}});
          },
          [&](const mir::MachineBoolLiteral& lit) -> Lowered {
            return constant({lir::ConstantInt{.value = lit.value ? 1 : 0}});
          },
          [&](const mir::MachineIntLiteral& lit) -> Lowered {
            return constant({lir::ConstantInt{.value = lit.value}});
          },
          [&](const mir::ReferenceExpr& reference) -> Lowered {
            if (mir::IsPlace(expr.data)) {
              return placed();
            }
            return ReferenceValue(reference.target, type);
          },
          [&](const mir::CallExpr& call) -> Lowered {
            const lir::LocalId result =
                NewTransient(unit_->TranslateType(type));
            auto called = LowerCallInto(
                block, call, type, lir::Transient{.value = result});
            if (!called) {
              return std::unexpected(std::move(called.error()));
            }
            return lir::Use{.value = result};
          },
          [&](const mir::NewExpr& allocation) -> Lowered {
            return LowerNew(block, allocation, type);
          },
          [&](const mir::FieldAccessExpr&) -> Lowered { return placed(); },
          [&](const mir::SliceExpr&) -> Lowered { return placed(); },
          [&](const mir::IndexExpr&) -> Lowered { return placed(); },
          [&](const mir::DerefExpr&) -> Lowered { return placed(); },
          [&](const mir::AssignExpr& assign) -> Lowered {
            return LowerAssign(block, assign);
          },
          // A value made on more than one path, or part by part, is made in
          // storage, and read out of it.
          [&](const mir::ConditionalExpr&) -> Lowered {
            return LowerAsTemp(block, id, unit_->TranslateType(type));
          },
          [&](const mir::CompositeExpr& composite) -> Lowered {
            const lir::TypeId built = unit_->TranslateType(type);
            if (!IsMadeInPlace(block, composite.parts, built)) {
              return computed();
            }
            return LowerAsTemp(block, id, built);
          },
          [&](const mir::TaggedUnionExpr&) -> Lowered {
            return LowerAsTemp(block, id, unit_->TranslateType(type));
          },
          [&](const mir::ClosureExpr& closure) -> Lowered {
            return LowerAsTemp(
                block, id, unit_->ClosureValueType(closure.closure));
          },
          [&](const mir::BlockExpr& be) -> Lowered {
            return LowerBlockExpr(block.child_scopes.Get(be.scope), be.value);
          },
          [&](const mir::MoveExpr& m) -> Lowered {
            // A move is a last use; it changes neither the value nor its
            // type, so it reads its operand as a copy does. An owned value
            // moved out of a local's slot takes the local's end with it, so
            // whatever takes the value owns it and the local, ending,
            // releases nothing, as rustc's drop elaboration leaves a place
            // moved out of with nothing to drop; a local holding the value in
            // a box gives back only the box's storage. A value only lent to
            // this body owes no end here, and what takes it copies it.
            auto value = LowerRead(block, m.operand);
            if (!value || !NeedsEnd(lir::OperandType(fn_, *value))) {
              return value;
            }
            const std::optional<mir::WholeValue> moved =
                mir::WholeValueAt(unit_->Mir().types, block, m.operand);
            if (!moved.has_value()) {
              return value;
            }
            if (const std::optional<std::size_t> owed =
                    OwedEndOfLocal(moved->local)) {
              switch (moved->held_in) {
                case mir::HeldIn::kTheLocal:
                  PassEndAt(*owed);
                  break;
                case mir::HeldIn::kItsBox:
                  OweOnlyStorageAt(*owed);
                  break;
              }
              OpenScope(EndValue{.value = std::get<lir::Use>(*value).value});
            }
            return value;
          },
          [&](const mir::CopyExpr& c) -> Lowered {
            return LowerRead(block, c.place);
          },
          [&](const mir::AwaitExpr& await) -> Lowered {
            return LowerCoroutineAwait(block, await, type);
          },
          [&](const mir::WaitExpr& wait) -> Lowered {
            // Parking this body at the wait, handed over by its promise as a
            // C++ awaiter is handed the coroutine suspending at it, answers
            // whether it must give up control; where it must, a control edge
            // hands control back to the scheduler, which resumes at the next
            // block. Every wait differs only in what built it.
            auto held = LowerPlace(block, wait.wait);
            if (!held) {
              return std::unexpected(std::move(held.error()));
            }
            const lir::TypeId held_type =
                unit_->TranslateType(block.exprs.Get(wait.wait).type);
            auto parked = EmitCallTo(
                lir::CoroutineTarget{.op = lir::CoroutineTarget::Op::kPark},
                {CurrentRuntime(), Promise(),
                 AddressOf(*std::move(held), held_type)},
                unit_->MachineBoolType());
            if (!parked) {
              return std::unexpected(std::move(parked.error()));
            }
            auto suspended = SuspendIf(*std::move(parked));
            if (!suspended) {
              return std::unexpected(std::move(suspended.error()));
            }
            // Resuming is a point where this execution regains control, so
            // a target it is inside may have been disabled while it was
            // away.
            auto checked = TakeDepartureIfDue();
            if (!checked) {
              return std::unexpected(std::move(checked.error()));
            }
            return VoidValue();
          },
          [&](const mir::BorrowExpr&) -> Lowered { return computed(); },
          [&](const mir::AddressOfExpr&) -> Lowered { return computed(); },
          [&](const mir::CastExpr& cast) -> Lowered {
            return LowerReadAsAnother(block, cast.operand, type);
          },
          [&](const mir::DiscriminantExpr&) -> Lowered { return computed(); },
          [&](const mir::UnaryExpr&) -> Lowered { return computed(); },
          [&](const mir::BinaryExpr&) -> Lowered { return computed(); },
      },
      expr.data);
  return diag::WithFallbackSpan(std::move(lowered), span_);
}

auto FunctionLowerer::LowerReadAsAnother(
    const mir::Block& block, mir::ExprId operand, mir::TypeId type)
    -> diag::Result<lir::Operand> {
  const lir::TypeId read_as = unit_->TranslateType(type);
  auto value = LowerExpr(block, operand);
  if (!value) {
    return std::unexpected(std::move(value.error()));
  }
  if (!unit_->Types().Get(read_as).IsOwnedStorageAddress()) {
    return Emit(read_as, lir::CastInstr{.operand = *std::move(value)});
  }
  const lir::Operand moved =
      Emit(read_as, lir::CastInstr{.operand = HandOn(*std::move(value))});
  OpenScope(EndValue{.value = std::get<lir::Use>(moved).value});
  return moved;
}

auto FunctionLowerer::LowerRvalue(const mir::Block& block, mir::ExprId id)
    -> diag::Result<TypedRvalue> {
  const mir::Expr& expr = block.exprs.Get(id);
  const diag::ApplySpanId from(span_, expr.span);
  const mir::TypeId type = expr.type;
  using Lowered = diag::Result<TypedRvalue>;
  const auto of_type = [&](lir::Rvalue value) -> Lowered {
    return TypedRvalue{
        .type = unit_->TranslateType(type), .value = std::move(value)};
  };
  // A form this answers by a value it reads or makes elsewhere is that value
  // moved, or copied where it is only lent, as rustc's `as_rvalue` answers
  // `Rvalue::Use` of an operand.
  const auto used = [&] -> Lowered {
    auto value = LowerExpr(block, id);
    if (!value) {
      return std::unexpected(std::move(value.error()));
    }
    return of_type(ConsumeIntoTransient(*std::move(value)));
  };
  Lowered lowered = std::visit(
      Overloaded{
          // A reference is the address of its referent: storage where it
          // lies, and a value in a slot that lasts to the end of the
          // full-expression, as clang binds a reference to a temporary.
          [&](const mir::BorrowExpr& borrow) -> Lowered {
            auto referent = PlaceHolding(block, borrow.operand);
            if (!referent) {
              return std::unexpected(std::move(referent.error()));
            }
            return of_type(lir::AddrOfInstr{.place = *std::move(referent)});
          },
          [&](const mir::AddressOfExpr& addr) -> Lowered {
            // A reference carries which form of storage it names rather
            // than stating it (LRM 13.5.2), and the two forms are different
            // storage with one type between them -- so an address taken
            // through one would name whichever form the type does not
            // admit. Reading and writing through a reference are its own
            // operations, and so is what a wait on it enrols on.
            if (const auto* opened = std::get_if<mir::DerefExpr>(
                    &block.exprs.Get(addr.operand).data);
                opened != nullptr &&
                unit_->Mir()
                    .types.Get(block.exprs.Get(opened->pointer).type)
                    .Borrows()) {
              throw InternalError(
                  "mir_to_lir: an address was taken through a reference, "
                  "where "
                  "the reference's own operations reach its storage");
            }
            auto place = LowerPlace(block, addr.operand);
            if (!place) {
              return std::unexpected(std::move(place.error()));
            }
            return of_type(lir::AddrOfInstr{.place = *std::move(place)});
          },
          [&](const mir::CastExpr& cast) -> Lowered {
            // A value held as the address of its storage is that one address
            // read as another type, and its end is carried over with it.
            if (unit_->Types()
                    .Get(unit_->TranslateType(type))
                    .IsOwnedStorageAddress()) {
              return used();
            }
            auto operand = LowerExpr(block, cast.operand);
            if (!operand) {
              return std::unexpected(std::move(operand.error()));
            }
            return of_type(lir::CastInstr{.operand = *std::move(operand)});
          },
          // A product's components and an array's elements each lie where the
          // type places them and are the value's own. A type naming neither is
          // a producer that built a composite of something not composed from
          // parts.
          [&](const mir::CompositeExpr& composite) -> Lowered {
            const lir::TypeId built = unit_->TranslateType(type);
            if (!lir::ProductElements(unit_->Lir(), built).has_value() &&
                !unit_->Types().Get(built).Is<lir::ArrayType>()) {
              throw InternalError(
                  "mir_to_lir: a composite's type names storage that is not "
                  "assembled from parts");
            }
            if (IsMadeInPlace(block, composite.parts, built)) {
              return used();
            }
            auto parts = LowerEachExpr(block, composite.parts);
            if (!parts) {
              return std::unexpected(std::move(parts.error()));
            }
            return of_type(lir::AggregateInstr{.parts = *std::move(parts)});
          },
          [&](const mir::TaggedUnionExpr&) { return used(); },
          // The tag is read where the union lies, as rustc reads an enum's
          // discriminant.
          [&](const mir::DiscriminantExpr& read) -> Lowered {
            auto place = PlaceHolding(block, read.tagged);
            if (!place) {
              return std::unexpected(std::move(place.error()));
            }
            return of_type(lir::DiscriminantInstr{.place = *std::move(place)});
          },
          [&](const mir::ClosureExpr& closure) -> Lowered {
            auto value = LowerExpr(block, id);
            if (!value) {
              return std::unexpected(std::move(value.error()));
            }
            return TypedRvalue{
                .type = unit_->ClosureValueType(closure.closure),
                .value = ConsumeIntoTransient(*std::move(value))};
          },
          [&](const mir::UnaryExpr& un) -> Lowered {
            auto operand = LowerExpr(block, un.operand);
            if (!operand) {
              return std::unexpected(std::move(operand.error()));
            }
            const lir::UnaryOp op = TranslateUnaryOp(un.op);
            // A logical-not over a machine boolean -- the reduced predicate a
            // real's or a reference's `!` produces before `from_bool` widens
            // it back -- stays a machine boolean; its surface 1-bit type is
            // restored by the enclosing `from_bool`.
            const lir::TypeId result_type =
                (op == lir::UnaryOp::kLogicalNot &&
                 lir::OperandType(fn_, *operand) == unit_->MachineBoolType())
                    ? unit_->MachineBoolType()
                    : unit_->TranslateType(type);
            return TypedRvalue{
                .type = result_type,
                .value =
                    lir::UnaryInstr{.op = op, .operand = *std::move(operand)}};
          },
          [&](const mir::BinaryExpr& bin) -> Lowered {
            const lir::BinaryOp op = TranslateBinaryOp(bin.op);
            auto lhs = LowerExpr(block, bin.lhs);
            if (!lhs) {
              return std::unexpected(std::move(lhs.error()));
            }
            auto rhs = LowerExpr(block, bin.rhs);
            if (!rhs) {
              return std::unexpected(std::move(rhs.error()));
            }
            return of_type(
                lir::BinaryInstr{
                    .op = op, .lhs = *std::move(lhs), .rhs = *std::move(rhs)});
          },
          [&](const mir::StringLiteral&) { return used(); },
          [&](const mir::FloatingLiteral&) { return used(); },
          [&](const mir::NullLiteral&) { return used(); },
          [&](const mir::MachineBoolLiteral&) { return used(); },
          [&](const mir::MachineIntLiteral&) { return used(); },
          [&](const mir::ReferenceExpr&) { return used(); },
          [&](const mir::CallExpr&) { return used(); },
          [&](const mir::NewExpr&) { return used(); },
          [&](const mir::FieldAccessExpr&) { return used(); },
          [&](const mir::SliceExpr&) { return used(); },
          [&](const mir::IndexExpr&) { return used(); },
          [&](const mir::DerefExpr&) { return used(); },
          [&](const mir::AssignExpr&) { return used(); },
          [&](const mir::ConditionalExpr&) { return used(); },
          [&](const mir::BlockExpr&) { return used(); },
          [&](const mir::MoveExpr&) { return used(); },
          // Bits lie at no address of their own, so a read of them makes its
          // value, where it goes, as an operator's result is made.
          [&](const mir::CopyExpr& read) -> Lowered {
            if (!std::holds_alternative<mir::SliceExpr>(
                    block.exprs.Get(read.place).data)) {
              return used();
            }
            auto bits = LowerPlace(block, read.place);
            if (!bits) {
              return std::unexpected(std::move(bits.error()));
            }
            return of_type(lir::LoadInstr{.place = *std::move(bits)});
          },
          [&](const mir::AwaitExpr&) { return used(); },
          [&](const mir::WaitExpr&) { return used(); },
      },
      expr.data);
  return diag::WithFallbackSpan(std::move(lowered), span_);
}

auto FunctionLowerer::LowerExprInto(
    const mir::Block& block, mir::ExprId id,
    const lir::Destination& destination) -> diag::Result<void> {
  const mir::Expr& expr = block.exprs.Get(id);
  const diag::ApplySpanId from(span_, expr.span);
  using Lowered = diag::Result<void>;
  // Every other form computes its value by one step put where it goes, as
  // rustc's `expr_into_dest` assigns what `as_rvalue` answers. A step that
  // reads a value rather than making one puts it in storage only as a value of
  // the storage's own, copied or moved in.
  const auto assigned = [&] -> Lowered {
    auto value = LowerRvalue(block, id);
    if (!value) {
      return std::unexpected(std::move(value.error()));
    }
    if (std::holds_alternative<lir::Place>(destination) &&
        !lir::MakesValue(unit_->Lir(), fn_, value->value, value->type)) {
      AssignFrom(destination, Emit(value->type, std::move(value->value)));
      return {};
    }
    Assign(destination, std::move(value->value));
    return {};
  };
  diag::Result<void> lowered = std::visit(
      Overloaded{
          [&](const mir::CallExpr& call) -> Lowered {
            return LowerCallInto(block, call, expr.type, destination);
          },
          [&](const mir::BlockExpr& be) -> Lowered {
            return LowerBlockExprInto(
                block.child_scopes.Get(be.scope), be.value, destination);
          },
          [&](const mir::MoveExpr&) { return assigned(); },
          [&](const mir::CopyExpr&) { return assigned(); },
          [&](const mir::StringLiteral&) { return assigned(); },
          [&](const mir::FloatingLiteral&) { return assigned(); },
          [&](const mir::NullLiteral&) { return assigned(); },
          [&](const mir::MachineBoolLiteral&) { return assigned(); },
          [&](const mir::MachineIntLiteral&) { return assigned(); },
          [&](const mir::ReferenceExpr&) { return assigned(); },
          [&](const mir::NewExpr&) { return assigned(); },
          [&](const mir::BorrowExpr&) { return assigned(); },
          [&](const mir::AddressOfExpr&) { return assigned(); },
          [&](const mir::CastExpr&) { return assigned(); },
          [&](const mir::DiscriminantExpr&) { return assigned(); },
          [&](const mir::FieldAccessExpr&) { return assigned(); },
          [&](const mir::SliceExpr&) { return assigned(); },
          [&](const mir::IndexExpr&) { return assigned(); },
          [&](const mir::DerefExpr&) { return assigned(); },
          [&](const mir::AssignExpr&) { return assigned(); },
          [&](const mir::UnaryExpr&) { return assigned(); },
          [&](const mir::BinaryExpr&) { return assigned(); },
          // A transient is defined once, so only storage takes an arm on each
          // path, or a part at a time.
          [&](const mir::ConditionalExpr& cond) -> Lowered {
            const auto* place = std::get_if<lir::Place>(&destination);
            if (place == nullptr) {
              return assigned();
            }
            return LowerConditionalInto(block, cond, *place);
          },
          [&](const mir::CompositeExpr& composite) -> Lowered {
            const auto* place = std::get_if<lir::Place>(&destination);
            if (place == nullptr ||
                !IsMadeInPlace(
                    block, composite.parts, unit_->TranslateType(expr.type))) {
              return assigned();
            }
            return LowerCompositeInto(block, expr, composite, *place);
          },
          [&](const mir::TaggedUnionExpr& built) -> Lowered {
            const auto* place = std::get_if<lir::Place>(&destination);
            if (place == nullptr) {
              return assigned();
            }
            return LowerTaggedUnionInto(block, expr, built, *place);
          },
          [&](const mir::ClosureExpr& closure) -> Lowered {
            const auto* place = std::get_if<lir::Place>(&destination);
            if (place == nullptr) {
              return assigned();
            }
            return LowerClosureInto(block, expr, closure, *place);
          },
          [&](const mir::AwaitExpr&) { return assigned(); },
          [&](const mir::WaitExpr&) { return assigned(); },
      },
      expr.data);
  return diag::WithFallbackSpan(std::move(lowered), span_);
}

// A body makes its answer in its return place, built in place as rustc's
// `expr_into_dest` builds into `_0`, and whoever takes it takes it there with
// its end: the caller, or for an execution its awaiter.
auto FunctionLowerer::LowerReturnInto(
    const mir::Block& block, const mir::ReturnStmt& stmt)
    -> diag::Result<void> {
  if (stmt.value.has_value()) {
    if (!fn_.return_place.has_value()) {
      throw InternalError(
          "mir_to_lir: a body answering nothing returns a value -- please "
          "report this as a bug");
    }
    auto made =
        LowerExprInto(block, *stmt.value, LocalPlace(*fn_.return_place));
    if (!made) {
      return made;
    }
  }
  // Returning leaves every guarded body between here and the frame's edge, so
  // each of their cleanups runs -- after the returned value is settled, which
  // a cleanup must not change.
  auto entered = ExitEntryAt(ReturnBlock(), 0);
  if (!entered) {
    return std::unexpected(std::move(entered.error()));
  }
  Terminate(lir::BranchTerm{.target = *entered});
  return {};
}

}  // namespace lyra::lowering::mir_to_lir
