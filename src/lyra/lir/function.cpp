#include "lyra/lir/function.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lir {

auto Function::AddArg(std::string name, TypeId type) -> LocalId {
  if (locals.size() != arg_count) {
    throw InternalError(
        "lir: a body takes an argument after a local of its own -- please "
        "report this as a bug");
  }
  ++arg_count;
  return locals.Add(
      LocalDecl{
          .name = std::move(name), .type = type, .kind = LocalKind::kValue});
}

auto Function::Arg(std::size_t position) const -> LocalId {
  if (position >= arg_count) {
    throw InternalError(
        std::format(
            "lir: argument {} is asked of a body taking {} -- please report "
            "this as a bug",
            position, arg_count));
  }
  return LocalId{static_cast<std::uint32_t>(position)};
}

auto OpenWriteOpName(OpenWriteTarget::Op op) -> std::string_view {
  switch (op) {
    case OpenWriteTarget::Op::kLand:
      return "land";
    case OpenWriteTarget::Op::kDesignated:
      return "designated";
    case OpenWriteTarget::Op::kMoved:
      return "moved";
  }
  throw InternalError("lir: unknown open-write operation");
}

auto ControlEffectOpName(ControlEffectTarget::Op op) -> std::string_view {
  switch (op) {
    case ControlEffectTarget::Op::kTakeDepartureIfDue:
      return "take_departure_if_due";
    case ControlEffectTarget::Op::kDeclineDeparture:
      return "decline_departure";
  }
  throw InternalError("lir: unknown control-effect operation");
}

auto DynamicStorageOpName(DynamicStorageTarget::Op op) -> std::string_view {
  switch (op) {
    case DynamicStorageTarget::Op::kAllocate:
      return "allocate";
    case DynamicStorageTarget::Op::kDeallocate:
      return "deallocate";
  }
  throw InternalError("lir: unknown dynamic-storage operation");
}

auto StorageOpName(StorageInstr::Op op) -> std::string_view {
  switch (op) {
    case StorageInstr::Op::kLive:
      return "storage_live";
    case StorageInstr::Op::kDead:
      return "storage_dead";
  }
  throw InternalError("lir: unknown storage operation");
}

auto CoroutineOpName(CoroutineTarget::Op op) -> std::string_view {
  switch (op) {
    case CoroutineTarget::Op::kAwaitSuspend:
      return "await_suspend";
    case CoroutineTarget::Op::kAwaitResume:
      return "await_resume";
    case CoroutineTarget::Op::kPark:
      return "park_coroutine";
  }
  throw InternalError("lir: unknown coroutine operation");
}

auto ReceiveDepartureCall() -> CallInstr {
  return CallInstr{
      .target = BuiltinTarget{.fn = support::BuiltinFn::kReceiveDeparture},
      .args = {}};
}

auto SuccessorsOf(const TerminatorData& terminator) -> std::vector<BlockId> {
  return std::visit(
      Overloaded{
          [](const ReturnTerm&) -> std::vector<BlockId> { return {}; },
          [](const BranchTerm& branch) -> std::vector<BlockId> {
            return {branch.target};
          },
          [](const CondBranchTerm& fork) -> std::vector<BlockId> {
            return {fork.if_true, fork.if_false};
          },
          [](const SwitchTerm& dispatch) {
            std::vector<BlockId> successors;
            successors.reserve(dispatch.targets.size() + 1);
            for (const SwitchTarget& to : dispatch.targets) {
              successors.push_back(to.target);
            }
            successors.push_back(dispatch.otherwise);
            return successors;
          },
          [](const SuspendTerm& suspension) -> std::vector<BlockId> {
            return {suspension.resume, suspension.abandoned};
          },
          [](const AbandonTerm&) -> std::vector<BlockId> { return {}; },
          [](const DepartTerm&) -> std::vector<BlockId> { return {}; },
          [](const UnwindResumeTerm&) -> std::vector<BlockId> { return {}; },
          [](const UnreachableTerm&) -> std::vector<BlockId> { return {}; },
          [](const InvokeTerm& call) -> std::vector<BlockId> {
            return {call.returned, call.unwind};
          },
          [](const ReceiveDepartureTerm& taken) -> std::vector<BlockId> {
            return {taken.then, taken.otherwise};
          }},
      terminator);
}

auto ReversePostorder(const Function& fn) -> std::vector<BlockId> {
  // A block is finished once everything it goes on to is, so the order they
  // finish in is the reverse of the one asked for. The visits under way are
  // kept here rather than on the stack, which a body's length would outgrow.
  struct Visit {
    BlockId block;
    std::vector<BlockId> yet_to_visit;
  };
  std::vector<bool> reached(fn.blocks.size(), false);
  std::vector<Visit> visit_stack;
  const auto visit = [&](BlockId block) {
    if (reached[block.value]) {
      return;
    }
    reached[block.value] = true;
    base::kEntriesWalked.Add(1);
    visit_stack.push_back(
        Visit{
            .block = block,
            .yet_to_visit =
                SuccessorsOf(fn.blocks.Get(block).terminator.data)});
  };

  std::vector<BlockId> finished;
  finished.reserve(fn.blocks.size());
  visit(kStartBlock);
  while (!visit_stack.empty()) {
    std::vector<BlockId>& yet_to_visit = visit_stack.back().yet_to_visit;
    if (yet_to_visit.empty()) {
      finished.push_back(visit_stack.back().block);
      visit_stack.pop_back();
      continue;
    }
    const BlockId next = yet_to_visit.back();
    yet_to_visit.pop_back();
    visit(next);
  }
  std::ranges::reverse(finished);
  return finished;
}

auto CallReturns(const CallTarget& target) -> bool {
  return std::visit(
      Overloaded{
          [](const FunctionTarget&) { return true; },
          [](const DispatchTarget&) { return true; },
          [](const InterfaceDispatchTarget&) { return true; },
          [](const IndirectTarget&) { return true; },
          [](const SymbolTarget&) { return true; },
          [](const ForeignTarget&) { return true; },
          [](const BuiltinTarget& builtin) {
            return support::RuntimeEntryOf(builtin.fn).returns;
          },
          [](const ConstructTarget&) { return true; },
          [](const CreationTarget&) { return true; },
          [](const OpenWriteTarget&) { return true; },
          [](const EndValueTarget&) { return true; },
          [](const CopyValueTarget&) { return true; },
          [](const RelocateValueTarget&) { return true; },
          [](const DynamicStorageTarget&) { return true; },
          [](const BuildCellTarget&) { return true; },
          // Declining a departure carries it on past this frame.
          [](const ControlEffectTarget& effect) {
            switch (effect.op) {
              case ControlEffectTarget::Op::kTakeDepartureIfDue:
                return true;
              case ControlEffectTarget::Op::kDeclineDeparture:
                return false;
            }
            throw InternalError("lir: unknown control-effect operation");
          },
          [](const CoroutineTarget&) { return true; }},
      target);
}

auto CallCanUnwind(
    const CompilationUnit& unit, const CallTarget& target, TypeId answer)
    -> bool {
  return std::visit(
      Overloaded{
          [&](const FunctionTarget& called) {
            return unit.functions.Declaration(called.function).can_unwind;
          },
          [](const DispatchTarget&) { return true; },
          [](const InterfaceDispatchTarget&) { return true; },
          [](const IndirectTarget&) { return true; },
          [](const SymbolTarget&) { return true; },
          [](const ForeignTarget&) { return true; },
          [](const BuiltinTarget& builtin) {
            return support::RuntimeEntryOf(builtin.fn).can_unwind;
          },
          // Building a value held as the address it is handed runs nothing.
          [&](const ConstructTarget&) {
            const Type& built = unit.types.Get(answer);
            if (const auto* library = built.As<LibraryType>()) {
              const std::optional<support::LibraryConstructor> entered =
                  support::DeclarationOf(library->decl).constructor;
              return !entered.has_value() ||
                     support::RuntimeEntryOf(entered->entry).can_unwind;
            }
            return !built.Is<ArrayType>() && !built.IsOwnedStorageAddress();
          },
          [](const CreationTarget&) { return false; },
          // Landing, answering the part and telling what moved only move
          // memory.
          [](const OpenWriteTarget& write) {
            switch (write.op) {
              case OpenWriteTarget::Op::kLand:
              case OpenWriteTarget::Op::kDesignated:
              case OpenWriteTarget::Op::kMoved:
                return false;
            }
            throw InternalError("lir: unknown open-write operation");
          },
          [](const EndValueTarget&) { return false; },
          [](const CopyValueTarget&) { return false; },
          [](const RelocateValueTarget&) { return false; },
          [](const DynamicStorageTarget&) { return false; },
          [](const BuildCellTarget&) { return false; },
          [](const ControlEffectTarget&) { return true; },
          // Suspending runs the design's code, resuming raises again whatever
          // that code raised, and parking may make a foreign call, which runs
          // the design's code too.
          [](const CoroutineTarget&) { return true; }},
      target);
}

auto OperandType(const Function& fn, const Operand& operand) -> TypeId {
  return std::visit(
      Overloaded{
          [&](const Use& use) { return fn.locals.Get(use.value).type; },
          [](const ConstOperand& c) { return c.type; },
          [](const ConstantRef& c) { return c.type; },
          [](const LayoutConst& c) { return c.type; },
          [](const PromiseAddress& p) { return p.type; }},
      operand);
}

}  // namespace lyra::lir
