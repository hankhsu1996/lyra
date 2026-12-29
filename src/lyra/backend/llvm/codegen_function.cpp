#include "lyra/backend/llvm/codegen_function.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <expected>
#include <format>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
#include <llvm/Support/Alignment.h>
#include <llvm/Support/Casting.h>

#include "lyra/backend/llvm/codegen_debug_info.hpp"
#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/codegen_types.hpp"
#include "lyra/backend/llvm/codegen_value_type.hpp"
#include "lyra/backend/llvm/emit_block.hpp"
#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/llvm_fn_abi.hpp"
#include "lyra/backend/llvm/runtime_entry.hpp"
#include "lyra/backend/llvm/target_lowering.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/place_query.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::backend::llvm_backend {

CodeGenFunction::CodeGenFunction(CodeGenModule& module, lir::FunctionId id)
    : module_(&module),
      id_(id),
      fn_(&module.Unit().functions.Get(id)),
      value_(module.UnitFunction(id)),
      builder_(module.Context()),
      lowering_(module.Unit(), *fn_),
      arranger_(module, lowering_),
      should_emit_lifetime_markers_(
          IsCoroutine() || module.ShouldEmitLifetimeMarkers()) {
}

auto CodeGenFunction::IsCoroutine() const -> bool {
  return module_->Unit().types.Get(fn_->result_type).Is<lir::CoroutineType>();
}

auto CodeGenFunction::BindParameters() -> void {
  // A parameter handed an immediate that is a pair takes two arguments, so an
  // argument's place is counted over the ones before it.
  unsigned next = 0;
  for (const lir::LocalId arg : fn_->Args()) {
    const lir::TypeId type = fn_->locals.Get(arg).type;
    if (!IsImmediate(module_->Unit().types.Get(type))) {
      // A view of a run crosses as two arguments, which no body the unit
      // states takes.
      if (module_->Types().Map(type)->isStructTy()) {
        throw InternalError(
            "llvm codegen: a body takes a structure, which crosses as its "
            "fields -- please report this as a bug");
      }
      values_.emplace(arg, value_->getArg(next++));
      continue;
    }
    llvm::Type* const crossed = module_->Types().ImmediateType(type);
    llvm::Value* immediate = nullptr;
    if (auto* const pair = llvm::dyn_cast<llvm::StructType>(crossed)) {
      immediate = llvm::PoisonValue::get(pair);
      for (unsigned plane = 0; plane < pair->getNumElements(); ++plane) {
        immediate = builder_.CreateInsertValue(
            immediate, value_->getArg(next++), {plane});
      }
    } else {
      immediate = value_->getArg(next++);
    }
    llvm::Value* const slot = StorageFor(type);
    module_->Types().StoreImmediate(builder_, type, immediate, slot);
    values_.emplace(arg, slot);
  }
}

void CodeGenFunction::ApplyDebugLocation(source::SpanId span) {
  if (CodeGenDebugInfo* const debug_info = module_->ModuleDebugInfo();
      debug_info != nullptr) {
    debug_info->EmitLocation(builder_, *value_, span);
  }
}

auto CodeGenFunction::Run() -> diag::Result<void> {
  // What the body does before its first statement -- the ramp of a coroutine,
  // its frame -- stands at its declaration, as clang's prologue does.
  if (CodeGenDebugInfo* const debug_info = module_->ModuleDebugInfo();
      debug_info != nullptr) {
    debug_info->EmitFunctionStart(
        *value_, module_->Unit().functions.Declaration(id_).name, fn_->span);
  }
  ApplyDebugLocation(fn_->span);

  blocks_.assign(fn_->blocks.size(), nullptr);
  landing_pads_.assign(fn_->blocks.size(), nullptr);
  ends_in_taking_ = BlocksEndingInTaking();
  // What decides at run time how this frame is unwound is named where the body
  // has a block reached only by unwinding, as rustc's code generation names it:
  // such a block says how unwinding goes on whether or not a call in the body
  // turns out to be able to unwind into it.
  if (std::ranges::any_of(fn_->blocks, &lir::BasicBlock::is_cleanup)) {
    value_->setPersonalityFn(
        llvm::cast<llvm::Constant>(
            module_->Module()
                .getOrInsertFunction(
                    "__gxx_personality_v0",
                    llvm::FunctionType::get(builder_.getInt32Ty(), true))
                .getCallee()));
  }

  // A coroutine body opens with its ramp -- promise, identity, frame, begin --
  // ahead of the body, and the slots that must survive a suspension are
  // allocated there, since only a slot allocated once the frame exists is moved
  // into it.
  llvm::BasicBlock* const entry =
      IsCoroutine()
          ? llvm::BasicBlock::Create(module_->Context(), "coro.ramp", value_)
          : BlockFor(lir::kStartBlock);
  builder_.SetInsertPoint(entry);
  if (IsCoroutine()) {
    OpenCoroutine();
  }

  // A place local is frame storage: its slot is allocated once, in the entry
  // block, so every path that reaches it names the same address. The return
  // place of an answer built where the caller says is the storage the caller
  // gave, as clang's return value is the address an indirect result arrives in,
  // a coroutine's lies in its promise, and any other is a slot like the rest.
  frame_storage_point_ =
      builder_.CreateAlloca(builder_.getInt8Ty(), nullptr, "frame.storage");
  BindParameters();
  for (const lir::LocalId id : fn_->locals.Ids()) {
    const lir::LocalDecl& local = fn_->locals.Get(id);
    if (!local.NamesStorage()) {
      continue;
    }
    if (id == fn_->return_place && IsCoroutine()) {
      values_.emplace(
          id, builder_.CreateConstInBoundsGEP1_64(
                  builder_.getInt8Ty(), coro_promise_,
                  module_->Types().PromiseLayoutOf(local.type).offsets.back()));
      continue;
    }
    if (id == fn_->return_place &&
        std::holds_alternative<ReturnIndirect>(
            CallArranger::ReturnOfBody(*module_, fn_->result_type))) {
      values_.emplace(id, value_->getArg(value_->arg_size() - 1));
      continue;
    }
    auto storage = LocalStorage(local.type);
    if (!storage) {
      return std::unexpected(std::move(storage.error()));
    }
    values_.emplace(id, *storage);
  }
  if (IsCoroutine()) {
    // The ramp only places the arguments in the frame. Where the body stops
    // before its first statement, and what ending it there owes, is the body's
    // own to state.
    builder_.CreateBr(BlockFor(lir::kStartBlock));
  }

  for (const lir::BlockId id : lir::ReversePostorder(*fn_)) {
    // Every call landing at this block is emitted by now, so its landing pad
    // stands after all of them here.
    if (llvm::BasicBlock* const landing = landing_pads_[id.value];
        landing != nullptr) {
      EmitBlock(builder_, landing);
    }
    EmitBlock(builder_, BlockFor(id));
    const lir::BasicBlock& block = fn_->blocks.Get(id);
    // Each instruction and terminator is generated for the piece of source it
    // was lowered from, so a failure or a refusal while generating it stands
    // there, and so does the code it is generated as.
    for (const lir::Instr& instr : block.instrs) {
      const diag::FailureContext at(instr.span);
      ApplyDebugLocation(instr.span);
      auto lowered = diag::WithFallbackSpan(LowerInstrInto(instr), instr.span);
      if (!lowered) {
        return std::unexpected(std::move(lowered.error()));
      }
      EndLifetimesOfInstr(builder_);
      lifetime_ends_after_instr_.clear();
    }
    const diag::FailureContext at(block.terminator.span);
    ApplyDebugLocation(block.terminator.span);
    auto terminated = diag::WithFallbackSpan(
        LowerTerminatorInto(block.terminator), block.terminator.span);
    if (!terminated) {
      return std::unexpected(std::move(terminated.error()));
    }
  }
  if (IsCoroutine()) {
    ApplyDebugLocation(fn_->span);
    CloseCoroutine();
  }
  frame_storage_point_->eraseFromParent();
  frame_storage_point_ = nullptr;
  return {};
}

auto CodeGenFunction::BlockFor(lir::BlockId id) -> llvm::BasicBlock* {
  llvm::BasicBlock*& block = blocks_[id.value];
  if (block == nullptr) {
    block = llvm::BasicBlock::Create(
        module_->Context(), std::format("bb{}", id.value), value_);
  }
  return block;
}

auto CodeGenFunction::FrameStorage(llvm::Type* type) -> llvm::Value* {
  llvm::IRBuilder<> at(frame_storage_point_);
  return at.CreateAlloca(type);
}

auto CodeGenFunction::LaidOutStorage(support::Layout layout) -> llvm::Value* {
  llvm::IRBuilder<> at(frame_storage_point_);
  llvm::AllocaInst* storage =
      at.CreateAlloca(llvm::ArrayType::get(at.getInt8Ty(), layout.size));
  storage->setAlignment(llvm::Align(layout.align));
  return storage;
}

auto CodeGenFunction::StorageFor(lir::TypeId type) -> llvm::Value* {
  if (!module_->Unit().types.Get(type).HasAggregateEvaluationKind()) {
    return nullptr;
  }
  return LaidOutStorage(module_->Types().LayoutOf(type).layout);
}

void CodeGenFunction::EmitLifetimeStart(llvm::Value* storage) {
  if (should_emit_lifetime_markers_) {
    builder_.CreateLifetimeStart(storage);
  }
}

void CodeGenFunction::EmitLifetimeEnd(
    llvm::Value* storage, llvm::IRBuilderBase& at) const {
  if (should_emit_lifetime_markers_) {
    at.CreateLifetimeEnd(storage);
  }
}

auto CodeGenFunction::LifetimeEndsAfterInstr(llvm::Value* storage)
    -> llvm::Value* {
  EmitLifetimeStart(storage);
  lifetime_ends_after_instr_.push_back(storage);
  return storage;
}

void CodeGenFunction::EndLifetimesOfInstr(llvm::IRBuilderBase& at) const {
  for (llvm::Value* const storage : lifetime_ends_after_instr_) {
    EmitLifetimeEnd(storage, at);
  }
}

auto CodeGenFunction::LocalStorage(lir::TypeId type)
    -> diag::Result<llvm::Value*> {
  if (!module_->Unit().types.Get(type).IsAddressOnly()) {
    llvm::Value* const owned = StorageFor(type);
    return owned != nullptr ? owned : FrameStorage(module_->Types().Map(type));
  }
  auto layout = module_->AllocationLayoutOf(type);
  if (!layout) {
    return std::unexpected(std::move(layout.error()));
  }
  return LaidOutStorage(*layout);
}

auto CodeGenFunction::ResolveDestination(
    const lir::Destination& destination, std::optional<lir::LocalId> holding)
    -> diag::Result<DestinationRef> {
  return std::visit(
      Overloaded{
          [&](const lir::Transient& defined) -> diag::Result<DestinationRef> {
            if (holding != defined.value) {
              return PendingOperand{.value = defined.value};
            }
            llvm::Value* const storage =
                StorageFor(fn_->locals.Get(defined.value).type);
            EmitLifetimeStart(storage);
            transient_storage_.emplace(defined.value, storage);
            return PendingOperand{.value = defined.value, .storage = storage};
          },
          [&](const lir::Place& place) -> diag::Result<DestinationRef> {
            auto address = ResolvePlaceAddress(place, PlaceAccess::kWrite);
            if (!address) {
              return std::unexpected(std::move(address.error()));
            }
            return PlaceRef{
                .address = *address,
                .type = lir::PlaceTypeBefore(
                    module_->Unit(), *fn_, place, std::ssize(place.chain))};
          }},
      destination);
}

auto CodeGenFunction::TypeOf(const DestinationRef& destination) const
    -> lir::TypeId {
  return std::visit(
      Overloaded{
          [&](const PendingOperand& pending) {
            return fn_->locals.Get(pending.value).type;
          },
          [](const PlaceRef& place) { return place.type; }},
      destination);
}

auto CodeGenFunction::StorageOf(const DestinationRef& destination) const
    -> llvm::Value* {
  if (!module_->Unit()
           .types.Get(TypeOf(destination))
           .HasAggregateEvaluationKind()) {
    return nullptr;
  }
  return std::visit(
      Overloaded{
          [](const PendingOperand& pending) {
            if (pending.storage == nullptr) {
              throw InternalError(
                  "llvm codegen: a value is built in bytes LIR does not end -- "
                  "please report this as a bug");
            }
            return pending.storage;
          },
          [](const PlaceRef& place) { return place.address; }},
      destination);
}

void CodeGenFunction::StoreInto(
    const DestinationRef& destination, llvm::Value* value,
    llvm::IRBuilderBase& at) {
  std::visit(
      Overloaded{
          [&](const PendingOperand& pending) {
            if (pending.storage != nullptr && value != pending.storage) {
              throw InternalError(
                  "llvm codegen: a value LIR says is built in bytes of its own "
                  "lies elsewhere -- please report this as a bug");
            }
            values_.emplace(pending.value, value);
          },
          // What lies in storage of its own was built where the place is.
          [&](const PlaceRef& place) {
            if (!module_->Unit()
                     .types.Get(place.type)
                     .HasAggregateEvaluationKind()) {
              at.CreateStore(value, place.address);
            }
          }},
      destination);
}

auto CodeGenFunction::Addresses(std::size_t count) const
    -> std::vector<LlvmArgAbi> {
  return std::vector<LlvmArgAbi>(
      count, CallArranger::Direct(module_->Types().Ptr()));
}

auto CodeGenFunction::CallEntry(
    std::string_view symbol, llvm::Type* result,
    std::vector<LlvmArgAbi> arranged, std::span<llvm::Value* const> args)
    -> llvm::Value* {
  return builder_.CreateCall(
      module_->RuntimeFunction(
          symbol, CallArranger::Arrange(
                      std::move(arranged), ReturnDirect{.type = result})),
      args);
}

auto CodeGenFunction::BuildInto(
    std::string_view symbol, std::vector<LlvmArgAbi> arranged,
    std::vector<llvm::Value*> args, llvm::Value* out) -> llvm::Value* {
  args.push_back(out);
  builder_.CreateCall(
      module_->RuntimeFunction(
          symbol, CallArranger::Arrange(
                      std::move(arranged),
                      ReturnIndirect{.returned = module_->Types().Ptr()})),
      args);
  return out;
}

auto CodeGenFunction::EndValue(lir::TypeId type, llvm::Value* value)
    -> diag::Result<void> {
  const std::array<llvm::Value*, 1> args{LocationOf(type, value)};
  return module_->EmitStep(builder_, type, support::ValueStep::kEnd, args);
}

auto CodeGenFunction::CopyValue(
    lir::TypeId type, llvm::Value* value, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  const std::array<llvm::Value*, 2> args{value, out};
  auto copied =
      module_->EmitStep(builder_, type, support::ValueStep::kCopy, args);
  if (!copied) {
    return std::unexpected(std::move(copied.error()));
  }
  return out;
}

auto CodeGenFunction::RelocateValue(
    lir::TypeId type, llvm::Value* value, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  const std::array<llvm::Value*, 2> args{value, out};
  auto relocated =
      module_->EmitStep(builder_, type, support::ValueStep::kRelocate, args);
  if (!relocated) {
    return std::unexpected(std::move(relocated.error()));
  }
  return out;
}

auto CodeGenFunction::AssignValue(
    lir::TypeId type, llvm::Value* value, llvm::Value* out)
    -> diag::Result<void> {
  const std::array<llvm::Value*, 2> args{out, value};
  return module_->EmitStep(builder_, type, support::ValueStep::kAssign, args);
}

// A value lying in storage of its own is named by that storage already; one
// held as itself -- a pointer owning what it points at -- is put in a slot of
// the frame, since a step takes where the value lies.
auto CodeGenFunction::LocationOf(lir::TypeId type, llvm::Value* value)
    -> llvm::Value* {
  if (module_->Unit().types.Get(type).HasAggregateEvaluationKind()) {
    return value;
  }
  llvm::Value* const slot =
      LifetimeEndsAfterInstr(FrameStorage(value->getType()));
  builder_.CreateStore(value, slot);
  return slot;
}

auto CodeGenFunction::ComponentAddress(
    lir::TypeId aggregate, llvm::Value* value, std::size_t index)
    -> llvm::Value* {
  return std::visit(
      Overloaded{
          [&](const ProductLayout* product) -> llvm::Value* {
            return builder_.CreateConstInBoundsGEP1_64(
                builder_.getInt8Ty(), value, product->offsets.at(index));
          },
          // Every member of a union lies at its start (LRM 7.3), as C reaches
          // one by retyping the union's own address.
          [&](const TaggedUnionFields*) -> llvm::Value* { return value; },
          [&](const ArrayLayout* array) -> llvm::Value* {
            return builder_.CreateConstInBoundsGEP1_64(
                builder_.getInt8Ty(), value, array->stride * index);
          }},
      module_->Types().FieldsOf(aggregate));
}

void CodeGenFunction::LowerStorage(const lir::StorageInstr& storage) {
  llvm::Value* const slot = fn_->locals.Get(storage.of).NamesStorage()
                                ? values_.at(storage.of)
                                : transient_storage_.at(storage.of);
  switch (storage.op) {
    case lir::StorageInstr::Op::kLive:
      EmitLifetimeStart(slot);
      return;
    case lir::StorageInstr::Op::kDead:
      EmitLifetimeEnd(slot, builder_);
      return;
  }
  throw InternalError("llvm codegen: unknown storage statement");
}

// The storage a place names, as its type says: the part a class of the
// library defines, the parts an object of a class is built of, or a member's
// storage as the declaration it lies in gives a member of its type -- the
// members a closure captures are copies it was built with -- which a variable's
// cell is too, whether a local or reached by a dereference.
auto CodeGenFunction::StorageAtPlace(const lir::Place& place)
    -> diag::Result<NamedStorage> {
  const lir::TypeId type = lir::PlaceType(module_->Unit(), *fn_, place);
  auto address = ResolvePlaceAddress(place, PlaceAccess::kRead);
  if (!address) {
    return std::unexpected(std::move(address.error()));
  }
  auto storage = lowering_.StorageAt(place);
  if (!storage) {
    return std::unexpected(std::move(storage.error()));
  }
  return NamedStorage{.type = type, .storage = *storage, .at = *address};
}

auto CodeGenFunction::LowerBeginStorage(const lir::BeginStorageInstr& begun)
    -> diag::Result<llvm::Value*> {
  auto named = StorageAtPlace(begun.place);
  if (!named) {
    return std::unexpected(std::move(named.error()));
  }
  if (!named->storage.has_value()) {
    module_->BeginParts(builder_, named->type, named->at);
    return nullptr;
  }
  if (auto built = module_->BeginStorageAt(
          builder_, named->type, *named->storage, named->at);
      !built) {
    return std::unexpected(std::move(built.error()));
  }
  return nullptr;
}

auto CodeGenFunction::LowerEndStorage(const lir::EndStorageInstr& ended)
    -> diag::Result<llvm::Value*> {
  auto named = StorageAtPlace(ended.place);
  if (!named) {
    return std::unexpected(std::move(named.error()));
  }
  if (!named->storage.has_value()) {
    module_->EndParts(builder_, named->type, named->at);
    return nullptr;
  }
  if (auto ended = module_->EndStorageAt(
          builder_, named->type, *named->storage, named->at);
      !ended) {
    return std::unexpected(std::move(ended.error()));
  }
  return nullptr;
}

// The class is kept as the object's definition, at its start, where the part
// every object begins with keeps it.
auto CodeGenFunction::LowerSetObjectClass(const lir::SetObjectClassInstr& set)
    -> diag::Result<llvm::Value*> {
  auto object = LowerOperand(set.object);
  if (!object) {
    return std::unexpected(std::move(object.error()));
  }
  auto definition = module_->DefinitionOf(set.cls);
  if (!definition) {
    return std::unexpected(std::move(definition.error()));
  }
  builder_.CreateStore(*definition, *object);
  return nullptr;
}

void CodeGenFunction::OpenCoroutine() {
  llvm::Module& mod = module_->Module();
  llvm::LLVMContext& ctx = module_->Context();
  llvm::PointerType* ptr_ty = builder_.getPtrTy();

  // The coroutine passes split only a body that declares itself one.
  value_->setPresplitCoroutine();

  // The frame holds the activation the engine queues and resumes as its
  // promise, where a C++ compiler lays a coroutine's promise out, so the engine
  // resumes this frame itself and reaches the activation through it. The value
  // the body completes with is its return place, which lies in the promise
  // after the activation, as `promise.return_value` puts it there in a C++
  // coroutine, so it lasts until the execution ends.
  const std::optional<lir::TypeId> answer = fn_->return_place.transform(
      [&](lir::LocalId place) { return fn_->locals.Get(place).type; });
  const support::Layout promise_layout =
      module_->Types().PromiseLayoutOf(answer).whole;
  llvm::AllocaInst* const promise = builder_.CreateAlloca(
      llvm::ArrayType::get(builder_.getInt8Ty(), promise_layout.size), nullptr,
      "promise");
  promise->setAlignment(llvm::Align(promise_layout.align));
  coro_promise_ = promise;

  llvm::Constant* null_ptr = llvm::ConstantPointerNull::get(ptr_ty);
  coro_id_ = builder_.CreateCall(
      llvm::Intrinsic::getOrInsertDeclaration(&mod, llvm::Intrinsic::coro_id),
      {builder_.getInt32(0), coro_promise_, null_ptr, null_ptr});
  // A frame is storage like any other the program asks for, so it comes from
  // the allocation function the rest comes from, and a request the host
  // refuses ends the program where every other refused request does.
  const llvm::FunctionCallee allocate = module_->OperatorNew();
  llvm::Value* const allocated_size = CoroutineFrameSize();
  llvm::Value* memory = builder_.CreateCall(allocate, {allocated_size});
  coro_handle_ = builder_.CreateCall(
      llvm::Intrinsic::getOrInsertDeclaration(
          &mod, llvm::Intrinsic::coro_begin),
      {coro_id_, memory});
  const std::array<llvm::Value*, 2> built{coro_promise_, coro_handle_};
  CallEntry(
      RuntimeSymbol(
          support::RuntimeObject{support::LibraryObject::kPromise},
          RuntimeOp::kConstruct),
      builder_.getVoidTy(), Addresses(2), built);

  coro_final_ = llvm::BasicBlock::Create(ctx, "coro.final", value_);
  coro_cleanup_ = llvm::BasicBlock::Create(ctx, "coro.cleanup", value_);
  coro_end_ = llvm::BasicBlock::Create(ctx, "coro.end", value_);
}

void CodeGenFunction::CloseCoroutine() {
  llvm::Module& mod = module_->Module();

  // A body that completes, by returning or by departing, suspends one final
  // time, so its owner still reads the handle as done before destroying it.
  // Every scope it opened has already ended, so there is nothing left to run on
  // the way out.
  EmitBlock(builder_, coro_final_);
  EmitCoroutineSuspend(nullptr, coro_cleanup_, true);

  EmitBlock(builder_, coro_cleanup_);
  const std::array<llvm::Value*, 1> ended{coro_promise_};
  CallEntry(
      RuntimeSymbol(
          support::RuntimeObject{support::LibraryObject::kPromise},
          RuntimeOp::kDestroy),
      builder_.getVoidTy(), Addresses(1), ended);
  llvm::Value* frame = builder_.CreateCall(
      llvm::Intrinsic::getOrInsertDeclaration(&mod, llvm::Intrinsic::coro_free),
      {coro_id_, coro_handle_});
  const llvm::FunctionCallee release = module_->SizedOperatorDelete();
  llvm::Value* const released_size = CoroutineFrameSize();
  builder_.CreateCall(release, {frame, released_size});
  builder_.CreateBr(coro_end_);

  EmitBlock(builder_, coro_end_);
  builder_.CreateCall(
      llvm::Intrinsic::getOrInsertDeclaration(&mod, llvm::Intrinsic::coro_end),
      {coro_handle_, builder_.getInt1(false),
       llvm::ConstantTokenNone::get(module_->Context())});
  builder_.CreateRet(coro_handle_);
}

auto CodeGenFunction::CoroutineFrameSize() -> llvm::Value* {
  return builder_.CreateCall(
      llvm::Intrinsic::getOrInsertDeclaration(
          &module_->Module(), llvm::Intrinsic::coro_size,
          {builder_.getInt64Ty()}),
      {});
}

void CodeGenFunction::EmitCoroutineSuspend(
    llvm::BasicBlock* resume, llvm::BasicBlock* abandoned, bool is_final) {
  llvm::Module& mod = module_->Module();
  llvm::Value* save = builder_.CreateCall(
      llvm::Intrinsic::getOrInsertDeclaration(&mod, llvm::Intrinsic::coro_save),
      {coro_handle_});
  if (is_final) {
    // The last suspension awaits what the promise answers, as a C++
    // coroutine's final suspension does: control goes on in the frame it names
    // -- the body that awaited this one, or none -- without returning to
    // whoever resumed this body first.
    llvm::PointerType* const ptr_ty = builder_.getPtrTy();
    llvm::FunctionCallee transfer = module_->RuntimeFunction(
        RuntimeSymbol(
            support::RuntimeObject{support::LibraryObject::kPromise},
            RuntimeOp::kFinalSuspend),
        CallArranger::Arrange(Addresses(2), ReturnDirect{.type = ptr_ty}));
    builder_.CreateCall(
        llvm::Intrinsic::getOrInsertDeclaration(
            &mod, llvm::Intrinsic::coro_await_suspend_handle),
        {coro_promise_, coro_handle_, transfer.getCallee()});
  }
  llvm::Value* arm = builder_.CreateCall(
      llvm::Intrinsic::getOrInsertDeclaration(
          &mod, llvm::Intrinsic::coro_suspend),
      {save, builder_.getInt1(is_final)});
  // The suspension's three arms: the caller regains control (the default), the
  // body resumes where it left off, or the execution is ended where it stands.
  llvm::SwitchInst* arms = builder_.CreateSwitch(arm, coro_end_, 2);
  if (resume != nullptr) {
    arms->addCase(builder_.getInt8(0), resume);
  }
  arms->addCase(builder_.getInt8(1), abandoned);
}

auto CodeGenFunction::LowerTerminatorInto(const lir::Terminator& terminator)
    -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [&](const lir::ReturnTerm&) -> diag::Result<void> {
            if (IsCoroutine()) {
              // A coroutine completes through its final suspension, having
              // told its promise it returned; its owner reads how it completed
              // from that promise, never from a returned value.
              const std::array<llvm::Value*, 1> args{coro_promise_};
              CallEntry(
                  RuntimeSymbol(
                      support::RuntimeObject{support::LibraryObject::kPromise},
                      RuntimeOp::kReturnVoid),
                  builder_.getVoidTy(), Addresses(1), args);
              builder_.CreateBr(coro_final_);
              return {};
            }
            if (!fn_->return_place.has_value()) {
              builder_.CreateRetVoid();
              return {};
            }
            // An answer the caller gave storage for is already there, which the
            // body answers with as an entry does.
            llvm::Value* answer = values_.at(*fn_->return_place);
            builder_.CreateRet(
                std::visit(
                    Overloaded{
                        [&](const ReturnDirect& direct) -> llvm::Value* {
                          return builder_.CreateLoad(direct.type, answer);
                        },
                        [&](const ReturnImmediate& immediate) {
                          return module_->Types().LoadImmediate(
                              builder_, immediate.type, answer);
                        },
                        [&](const ReturnIndirect&) { return answer; }},
                    CallArranger::ReturnOfBody(*module_, fn_->result_type)));
            return {};
          },
          [&](const lir::BranchTerm& br) -> diag::Result<void> {
            builder_.CreateBr(BlockFor(br.target));
            return {};
          },
          [&](const lir::CondBranchTerm& br) -> diag::Result<void> {
            auto condition = LowerOperand(br.condition);
            if (!condition) {
              return std::unexpected(std::move(condition.error()));
            }
            builder_.CreateCondBr(
                *condition, BlockFor(br.if_true), BlockFor(br.if_false));
            return {};
          },
          [&](const lir::SwitchTerm& s) -> diag::Result<void> {
            auto discriminant = LowerOperand(s.discriminant);
            if (!discriminant) {
              return std::unexpected(std::move(discriminant.error()));
            }
            auto* const type =
                llvm::cast<llvm::IntegerType>((*discriminant)->getType());
            llvm::SwitchInst* const dispatch = builder_.CreateSwitch(
                *discriminant, BlockFor(s.otherwise),
                static_cast<unsigned>(s.targets.size()));
            for (const lir::SwitchTarget& target : s.targets) {
              dispatch->addCase(
                  llvm::ConstantInt::getSigned(type, target.value),
                  BlockFor(target.target));
            }
            return {};
          },
          [&](const lir::SuspendTerm& s) -> diag::Result<void> {
            // The wakeup source was registered by the calls preceding this
            // terminator; the suspension only hands control back and names the
            // two blocks control can reach from here.
            EmitCoroutineSuspend(
                BlockFor(s.resume), BlockFor(s.abandoned), false);
            return {};
          },
          [&](const lir::AbandonTerm&) -> diag::Result<void> {
            builder_.CreateBr(coro_cleanup_);
            return {};
          },
          [&](const lir::DepartTerm& depart) -> diag::Result<void> {
            auto departure = LowerOperand(depart.departure);
            if (!departure) {
              return std::unexpected(std::move(departure.error()));
            }
            // The departure goes to the promise of the body it leaves, which
            // it leaves through its final suspension, as a return does. That
            // suspension is where releasing the frame finds it stopped.
            const std::array<llvm::Value*, 2> args{coro_promise_, *departure};
            llvm::Type* const result = builder_.getVoidTy();
            CallEntry(
                RuntimeSymbol(RuntimeOp::kSettleDeparture), result,
                Addresses(2), args);
            builder_.CreateBr(coro_final_);
            return {};
          },
          [&](const lir::UnwindResumeTerm&) -> diag::Result<void> {
            ResumeUnwinding();
            return {};
          },
          [&](const lir::ReceiveDepartureTerm& taken) -> diag::Result<void> {
            return LowerReceiveDepartureInto(taken);
          },
          [&](const lir::UnreachableTerm&) -> diag::Result<void> {
            builder_.CreateUnreachable();
            return {};
          },
          [&](const lir::InvokeTerm& call) -> diag::Result<void> {
            auto destination = ResolveDestination(
                call.destination,
                lir::LocalHolding(
                    module_->Unit(), *fn_, call.destination, call.call.target));
            if (!destination) {
              return std::unexpected(std::move(destination.error()));
            }
            llvm::BasicBlock* const returned = BlockFor(call.returned);
            auto answered = LowerInvoke(call.call, *destination, returned, [&] {
              return LandingPadFor(call.unwind);
            });
            if (!answered) {
              return std::unexpected(std::move(answered.error()));
            }
            // An answer exists only where the call returned to, so that is
            // where it is put.
            llvm::IRBuilder<> at(returned);
            StoreInto(*destination, *answered, at);
            EndLifetimesOfInstr(at);
            lifetime_ends_after_instr_.clear();
            return {};
          }},
      terminator.data);
}

auto CodeGenFunction::OperandType(const lir::Operand& operand) const
    -> lir::TypeId {
  return lir::OperandType(*fn_, operand);
}

auto CodeGenFunction::DomainOf(lir::TypeId type) const
    -> diag::Result<support::ValueDomain> {
  return module_->DomainOf(type);
}

}  // namespace lyra::backend::llvm_backend
