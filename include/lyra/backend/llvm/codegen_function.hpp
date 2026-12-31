#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <unordered_map>
#include <variant>
#include <vector>

#include <llvm/ADT/STLFunctionalExtras.h>
#include <llvm/IR/Attributes.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/IRBuilder.h>

#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/codegen_types.hpp"
#include "lyra/backend/llvm/codegen_value_type.hpp"
#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/llvm_fn_abi.hpp"
#include "lyra/backend/llvm/operand_value.hpp"
#include "lyra/backend/llvm/target_lowering.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/member_ref.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/runtime/object_layout.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/declared_member_storage.hpp"
#include "lyra/support/integral_operation.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_domain.hpp"

namespace llvm {
class BasicBlock;
class Function;
class FunctionCallee;
class Instruction;
class Value;
}  // namespace llvm

namespace lyra::backend::llvm_backend {

class CodeGenModule;
struct Planes;

// The operation an operator of the layer above is over integral values (LRM
// 11.4).
auto IntegralOpOf(lir::BinaryOp op) -> support::IntegralOp;
auto IntegralOpOf(lir::UnaryOp op) -> support::IntegralOp;

// Per-function code generation: lowers one LIR callable body into its LLVM
// function. Each LIR value becomes the registers it is held in; reads resolve
// through the per-function value map. Everything shared across the module's
// functions is reached through the owning module-level code generation and
// never held here, so a body carries no state that outlives it.
class CodeGenFunction {
 public:
  CodeGenFunction(CodeGenModule& module, lir::FunctionId id);

  auto Run() -> diag::Result<void>;

 private:
  // A call with its callee and its arguments settled, which is everything the
  // two forms of a call share: one continues in place, the other names where a
  // departure lands, and nothing about resolving the callee differs.
  struct ResolvedCall {
    llvm::FunctionCallee callee;
    std::vector<llvm::Value*> args;
    llvm::AttributeList attributes;
    // How its answer comes back.
    ReturnInfo ret;
    // The storage the callee builds its answer in where that is how it comes
    // back, and nothing otherwise.
    llvm::Value* return_slot;
  };

  // The value of each of the body's parameters: the argument it is handed, or
  // the two for one held in two registers.
  auto BindParameters() -> void;
  // Makes what is emitted next stand at `span` for a debugger, where the
  // module states lines, as clang's `ApplyDebugLocation` does.
  void ApplyDebugLocation(source::SpanId span);
  // The LLVM block the block `id` is emitted into, made the first time it is
  // named, as rustc's `llbb`, so a branch can name one not yet emitted.
  auto BlockFor(lir::BlockId id) -> llvm::BasicBlock*;
  auto LowerInstrInto(const lir::Instr& instr) -> diag::Result<void>;
  // An assignment: its value computed and put where its destination says.
  auto LowerAssignInto(const lir::AssignInstr& assign) -> diag::Result<void>;
  // The value a place holds ended, and the one made in its stead put there.
  auto LowerEndAndReplaceInto(const lir::EndAndReplaceInstr& replaced)
      -> diag::Result<void>;
  // What this target makes of a LIR destination, named as rustc's codegen
  // names what it makes of a MIR place, operand or local (`PlaceRef`,
  // `OperandRef`, `LocalRef`): a transient still to be defined, as rustc's
  // `LocalRef::PendingOperand`, with the bytes of its own LIR says its value is
  // made in, or none; or storage lying at `address` that holds a value of
  // `type`, as rustc's `PlaceRef`.
  struct PendingOperand {
    lir::LocalId value;
    llvm::Value* storage = nullptr;
  };
  struct PlaceRef {
    llvm::Value* address = nullptr;
    lir::TypeId type;
  };
  using DestinationRef = std::variant<PendingOperand, PlaceRef>;
  // `holding` is the local whose bytes the value put there lies in, as LIR
  // answers it. Where that is the transient itself its bytes come into use
  // here, ahead of any branch the step expands to.
  auto ResolveDestination(
      const lir::Destination& destination, std::optional<lir::LocalId> holding)
      -> diag::Result<DestinationRef>;
  // The type of the value `destination` holds.
  [[nodiscard]] auto TypeOf(const DestinationRef& destination) const
      -> lir::TypeId;
  // The storage a value lying in storage is built in: the place `destination`
  // names, or the bytes of its own a transient was given. Nothing for a value
  // computed as itself. Building one for a transient LIR gave no bytes is a
  // fault of the compiler, since nothing would end them.
  [[nodiscard]] auto StorageOf(const DestinationRef& destination) const
      -> llvm::Value*;
  // What an rvalue computes, built in the storage its destination gives where
  // it is built in storage, as rustc's `codegen_rvalue` and
  // `codegen_rvalue_operand` do for a place and for an operand.
  auto LowerRvalue(const lir::Rvalue& value, const DestinationRef& destination)
      -> diag::Result<OperandValue>;

  // Storage in the body's own frame, allocated where the body opens: every
  // path reaching an instruction then names the same storage, and a loop
  // reuses it rather than growing the stack on each turn.
  auto FrameStorage(llvm::Type* type) -> llvm::Value*;
  // Frame storage of the size and alignment `layout` states.
  auto LaidOutStorage(support::Layout layout) -> llvm::Value*;
  // Frame storage a value of `type` is laid out in.
  auto StorageFor(lir::TypeId type) -> llvm::Value*;
  // The storage a callee builds an answer of `type` in: `out`, or, for an
  // immediate, which is given none, storage lasting as long as the instruction,
  // from which it is loaded once the call returned.
  auto StorageForAnswer(lir::TypeId type, llvm::Value* out) -> llvm::Value*;
  // Whether a value of `type` is a scalar of the design computed with in
  // registers, which the library takes by where it lies.
  [[nodiscard]] auto IsImmediate(lir::TypeId type) const -> bool;
  // Whether an operand of `type` names its value by where it lies, as clang's
  // function of this name answers; any other is the value itself.
  [[nodiscard]] auto HasAggregateEvaluationKind(lir::TypeId type) const -> bool;
  // The operand the value of `type` lying at `address` is, as rustc's
  // `load_operand` makes one: that address, or the value loaded from it.
  auto LoadOperand(lir::TypeId type, llvm::Value* address) -> OperandValue;
  // The block the call just made returns to, where what it answered is read,
  // since that exists nowhere else.
  auto BlockReturnedTo() -> llvm::BasicBlock*;
  // `LoadOperand` of what the call just made answered in storage.
  auto LoadOnReturn(lir::TypeId type, llvm::Value* address) -> OperandValue;
  // The value the call just made answered with by returning `answered`.
  auto ReturnedValue(llvm::Value* answered) -> OperandValue;
  // The operand of `type` an entry of the library just called answered with by
  // returning `answered`: where the value lies, for one held in storage, and
  // the value itself otherwise.
  auto LibraryAnswer(lir::TypeId type, llvm::Value* answered) -> OperandValue;
  // Where the bytes of frame storage come into use and go out of it, named as
  // clang names the two. Nothing is emitted where the body states no
  // lifetimes.
  void EmitLifetimeStart(llvm::Value* storage);
  void EmitLifetimeEnd(llvm::Value* storage, llvm::IRBuilderBase& at) const;
  // `storage`, frame storage only the instruction being lowered names, in use
  // from here to the end of that instruction, as rustc ends the copies of a
  // call's arguments (`lifetime_ends_after_call`). Where the instruction is
  // unwound out of, a coroutine ends it too, since it may wait again, and any
  // other body does not.
  auto LifetimeEndsAfterInstr(llvm::Value* storage) -> llvm::Value*;
  void EndLifetimesOfInstr(llvm::IRBuilderBase& at) const;
  // Frame storage for a local of `type`: the bytes of a value of it, or, of a
  // type that is storage rather than a value, those a complete object of it
  // takes, as a C++ local of class type takes its class's size. Fails where the
  // library gives a variable of the type no storage.
  auto LocalStorage(lir::TypeId type) -> diag::Result<llvm::Value*>;
  // Leaves what was computed where `destination` says, as rustc's
  // `store_return`: a pending transient becomes that value, and a value not
  // built in storage is stored into its place. A `value` standing for nothing
  // says that what computed it built it in that place already.
  void StoreInto(
      const DestinationRef& destination, const OperandValue& value,
      llvm::IRBuilderBase& at);
  // `count` arguments that are each an address this target computed.
  [[nodiscard]] auto Addresses(std::size_t count) const
      -> std::vector<LlvmArgAbi>;
  // Calls the library entry `symbol` on this target's own account, handing it
  // `args` as `arranged` says each of what they were built from crosses. The
  // entry answers the machine value `result`, which is what this answers.
  auto CallEntry(
      std::string_view symbol, llvm::Type* result,
      std::vector<LlvmArgAbi> arranged, std::span<llvm::Value* const> args)
      -> llvm::Value*;
  // The same of an entry that builds its answer in `out`, handed to it last;
  // what the call answers is `out`.
  auto BuildInto(
      std::string_view symbol, std::vector<LlvmArgAbi> arranged,
      std::vector<llvm::Value*> args, llvm::Value* out) -> llvm::Value*;
  // The steps of an owned value's life, each carried out as the unit says.
  // `EndValue` ends the value `value` names. `CopyValue` builds a second value
  // equal to it in the unbuilt storage `out`, and answers `out`.
  // `RelocateValue` relocates it into `out` and answers `out`: the value lives
  // in `out` and nowhere else, and nothing of the storage it left is owed an
  // end. `AssignValue` writes it into the value already built at `out`, which
  // goes on being that value. Each fails where the step is the library's to
  // carry out and has to be handed a type the library does not realize.
  auto EndValue(lir::TypeId type, const OperandValue& value)
      -> diag::Result<void>;
  auto CopyValue(lir::TypeId type, llvm::Value* value, llvm::Value* out)
      -> diag::Result<llvm::Value*>;
  auto RelocateValue(lir::TypeId type, llvm::Value* value, llvm::Value* out)
      -> diag::Result<llvm::Value*>;
  auto AssignValue(lir::TypeId type, llvm::Value* value, llvm::Value* out)
      -> diag::Result<void>;
  // Where the value `value` of `type` lies, which is what a step of it and an
  // entry of the library take: one that is no address of itself is put in
  // storage that lasts as long as the instruction.
  auto LocationOf(lir::TypeId type, const OperandValue& value) -> llvm::Value*;
  // The storage a place names: its type, how a member of that type is held
  // where the place lies -- nothing for the parts of an object, which its class
  // begins and ends -- and where it lies.
  struct NamedStorage {
    lir::TypeId type;
    std::optional<support::DeclaredMemberStorage> storage;
    llvm::Value* at = nullptr;
  };
  auto StorageAtPlace(const lir::Place& place) -> diag::Result<NamedStorage>;
  // Begins, or ends, the storage at the place a statement names.
  auto LowerBeginStorage(const lir::BeginStorageInstr& begun)
      -> diag::Result<llvm::Value*>;
  auto LowerEndStorage(const lir::EndStorageInstr& ended)
      -> diag::Result<llvm::Value*>;
  void LowerStorage(const lir::StorageInstr& storage);
  auto LowerSetObjectClass(const lir::SetObjectClassInstr& set)
      -> diag::Result<llvm::Value*>;
  auto LowerSetDiscriminant(const lir::SetDiscriminantInstr& set)
      -> diag::Result<llvm::Value*>;
  auto LowerSetClosureVTable(const lir::SetClosureVTableInstr& set)
      -> diag::Result<llvm::Value*>;

  // A value an operation is handed, with the type it is a value of.
  struct OperandRef {
    OperandValue value;
    lir::TypeId type;
  };
  // The two destinations of a call that can be unwound out of, as LLVM names
  // those of an invoke (`InvokeInst::getNormalDest`, `getUnwindDest`): the
  // block the call returns to, and the landing unwinding out of it reaches,
  // asked for where the call is made, since that is where what it has to end is
  // known.
  struct InvokeDest {
    llvm::BasicBlock* normal;
    llvm::function_ref<llvm::BasicBlock*()> unwind;
  };
  // The call on `callee`, made the way the place it is emitted at asks: naming
  // where a departure lands where the call being lowered names one, and
  // continuing in place everywhere else. What it answers is the call. The call
  // has the `attributes` its callee is declared with, which nothing else tells
  // LLVM where the callee is a value.
  auto EmitCallOrInvoke(
      llvm::FunctionCallee callee, std::span<llvm::Value* const> args,
      llvm::AttributeList attributes) -> llvm::Value*;

  // What emits the operations over integral values (LRM 11.4): an emitter of
  // its own built over this one, as clang keeps scalar expressions apart from
  // the function they are emitted into.
  class IntegralEmitter;
  // `op` applied to `operands`, answering at `answer_type`: the instructions
  // it is on planes where the operation is stated that way, and a call on the
  // library's entry otherwise.
  // An answer lying in storage is laid out in `out`, which is what this answers
  // with; an immediate and a machine answer are the value itself. `out` may be
  // an operand's own storage, every operand being read before anything is
  // written.
  auto LowerIntegral(
      support::IntegralOp op, std::span<const OperandRef> operands,
      lir::TypeId answer_type, llvm::Value* out) -> OperandValue;
  // One part of an integral value: where it starts within what it is a part
  // of, and the type that fixes how many bits it has.
  struct BitsPartRef {
    OperandRef start;
    lir::TypeId type;
  };
  // `bits` written over the bits `parts` name, outermost first, in the value
  // of type `whole` lying at `at`, as instructions: on planes within one word,
  // and into the words the bits span past it. Emits nothing and answers false
  // where the bits are more than a frame keeps in a value wider than a word.
  auto StoreBitsInPlace(
      llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
      OperandRef bits) -> bool;
  // The same however many the bits are, by a call where they are more than
  // that.
  auto StoreBitsAt(
      llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
      const OperandRef& bits) -> diag::Result<void>;
  // The bits `parts` name, outermost first, of the value of type `whole` lying
  // at `at`, as a value of `answer_type`, built in `out` where it lies in
  // storage, as instructions: on planes within one word, and from the words the
  // bits span past it. Emits nothing and answers nothing of any other bits,
  // those of a one-word value read wider than a word among them.
  auto ReadBitsInPlace(
      llvm::Value* at, lir::TypeId whole, std::span<const BitsPartRef> parts,
      lir::TypeId answer_type, llvm::Value* out) -> std::optional<OperandValue>;
  // Each operand a call states, with the type it is a value of.
  auto LowerOperandRefs(std::span<const lir::Operand> operands)
      -> diag::Result<std::vector<OperandRef>>;
  // Where component `index` of a tuple, member `index` of a union, or element
  // `index` of a fixed-size array lives, given where the aggregate does.
  auto ComponentAddress(
      lir::TypeId aggregate, llvm::Value* value, std::size_t index)
      -> llvm::Value*;

  // The call settled against its convention, which alone decides whether the
  // callee builds its return value in a return slot, as clang's `EmitCall`
  // and rustc's `make_return_dest` read the return's ABI; `return_slot` is
  // asked for one only where it does.
  auto ResolveCall(
      const lir::CallInstr& call, lir::TypeId result_type,
      llvm::function_ref<llvm::Value*()> return_slot)
      -> diag::Result<ResolvedCall>;
  // What the call answers with: the value the callee builds in storage -- the
  // place `destination` names, or storage of its own for a transient -- the
  // callee's own answer otherwise, and nothing for a call that answers
  // nothing. Whether a target is entered as a callee or
  // realized as instructions of this body is decided by the target's kind and
  // the types it states, never by the values in hand.
  auto LowerCall(const lir::CallInstr& call, const DestinationRef& destination)
      -> diag::Result<OperandValue>;
  // The same for an ordinary call.
  auto LowerOrdinaryCall(
      const lir::CallInstr& call, const DestinationRef& destination)
      -> diag::Result<OperandValue>;
  // The call taking the thread back from a completed execution, which answers
  // where the value it completed with lies in its promise.
  auto LowerAwaitResume(const lir::CallInstr& call, lir::TypeId result_type)
      -> diag::Result<llvm::Value*>;
  // `call` made as an invoke returning to `normal` and unwinding to what
  // `unwind` answers, answering what the call answers. A call this body
  // realizes as its own instructions cannot be unwound out of, so control goes
  // on to `normal`.
  auto LowerInvoke(
      const lir::CallInstr& call, const DestinationRef& destination,
      llvm::BasicBlock* normal, llvm::function_ref<llvm::BasicBlock*()> unwind)
      -> diag::Result<OperandValue>;
  // The landing pad unwinding to the cleanup block `target` enters through,
  // one per target and shared by every call unwinding there, as clang shares
  // one per scope. It catches where the way out through `target` ends where
  // this body takes what is unwinding, so the platform's search for a taker
  // stops in this frame, and only lets it on its way otherwise. Either way what
  // arrived is kept in the frame's slot for it. A call of a coroutine with
  // storage only it names lands on a pad of its own, which ends that storage:
  // what a coroutine takes and goes on from may wait again.
  auto LandingPadFor(lir::BlockId target) -> llvm::BasicBlock*;
  // A landing pad that catches where `catches` holds, keeps what arrived in
  // the slot, and goes on with what `continue_at` emits.
  auto MakeLandingPad(bool catches, llvm::function_ref<void()> continue_at)
      -> llvm::BasicBlock*;
  // Which blocks reached only by unwinding lie on a way out that ends where
  // this body takes what is unwinding, by block: found once, walking back from
  // every taking point, as rustc's code generation finds its no-op landing
  // pads once per body.
  [[nodiscard]] auto BlocksEndingInTaking() const -> std::vector<bool>;
  // The frame storage a landing keeps what is unwinding in, read where it is
  // taken or carried on: one per function, as clang keeps one exception slot.
  auto ExceptionSlot() -> llvm::Value*;
  // A taking point: the catch begins with what the landing kept, the runtime
  // is asked inside it what arrived, and the catch ends on both ways out --
  // where the asking returns with a departure of the design, and where it
  // carries on what is not, to `otherwise` -- as clang begins a C++ catch and
  // pushes its end as a cleanup.
  auto LowerReceiveDepartureInto(const lir::ReceiveDepartureTerm& taken)
      -> diag::Result<void>;
  // Goes on unwinding out of the body with what the slot holds. A coroutine
  // unwound out of is done, and says so first.
  void ResumeUnwinding();
  // The C++ ABI's own begin and end of a catch, neither of which can be unwound
  // out of.
  void BeginCatch(llvm::Value* exception);
  void EndCatch();
  // What a landing pad yields and `resume` takes: the unwinder's pointer and a
  // selector no clause here reads.
  auto LandingPadType() -> llvm::StructType*;
  // What a call arranged as `abi` enters; a dispatch finds the body through
  // the definition of the object `args` leads with.
  auto ResolveCallee(
      const lir::CallInstr& call, lir::TypeId result_type, const LlvmFnAbi& abi,
      std::span<llvm::Value* const> args) -> diag::Result<llvm::FunctionCallee>;
  // The {pointer, length} view over `count` values lying at `storage`.
  auto ViewOver(llvm::Value* storage, std::uint64_t count) -> OperandValue;
  // A value whose type places its parts, every one a constant, copied into
  // `out` out of data of the module, as clang's aggregate build copies a
  // constant initializer.
  auto LowerAggregate(
      const lir::AggregateInstr& built, lir::TypeId result_type,
      llvm::Value* out) -> llvm::Value*;
  // The storage at `out` zeroed and its tag naming `member`, the member then
  // made at its start by whatever comes next.
  void SetDiscriminant(
      const TaggedUnionFields& layout, llvm::Value* out,
      base::ComponentIndex member);
  auto LowerDiscriminant(
      const lir::DiscriminantInstr& read, lir::TypeId result_type)
      -> diag::Result<llvm::Value*>;
  // What `place` holds, as a value of `result_type` is handed on: the value
  // itself, or the address of one lying in storage.
  auto LoadPlace(const lir::Place& place, lir::TypeId result_type)
      -> diag::Result<OperandValue>;
  // Where the value of `held_type` that `place` holds lies.
  auto ContentsAddress(const lir::Place& place, lir::TypeId held_type)
      -> diag::Result<llvm::Value*>;
  auto LowerStore(const lir::StoreInstr& store) -> diag::Result<llvm::Value*>;
  // Puts `operand` at `out` as a fill of zeros where it is a constant of no
  // bits but zeros and of a type that is its bytes; answers whether it did.
  auto FilledWithZeros(
      const lir::Operand& operand, lir::TypeId type, llvm::Value* out) -> bool;
  auto LowerUse(const lir::UseInstr& use, const DestinationRef& destination)
      -> diag::Result<OperandValue>;
  // What a place ending in steps selecting bits holds: the bits, read from the
  // value they lie in where it lies, and into `out` where a value of them lies
  // in storage, as instructions where they are stated on planes or reached by
  // words, and by the library's selection otherwise. Bits lie at no address of
  // their own, so a read of them makes a value, as a binary operation's does,
  // rather than naming one.
  auto LoadBits(
      const lir::Place& place, lir::TypeId result_type, llvm::Value* out)
      -> diag::Result<OperandValue>;
  // A store into a place ending in steps selecting bits: written where the
  // value lies, as instructions where they are stated on planes or reached by
  // words and by the library's insertion otherwise, or, into the value a write
  // in progress designates, by that value's own entry where the write has
  // something to consult, which hears which of them moved.
  auto StoreBits(const lir::StoreInstr& store) -> diag::Result<llvm::Value*>;
  // The steps of a place selecting bits, outermost first, each with where it
  // starts lowered.
  auto LowerBitsParts(std::span<const lir::Projection> slices)
      -> diag::Result<std::vector<BitsPartRef>>;
  // The parts some bits lie in, outermost first, as the runs an entry writing
  // the bits takes them as: a span over where each starts and how many bits it
  // has.
  auto OuterBitRuns(std::span<const BitsPartRef> parts) -> OperandValue;
  auto LowerAddrOf(
      const lir::AddrOfInstr& addr, lir::TypeId result_type, llvm::Value* out)
      -> diag::Result<llvm::Value*>;
  auto LowerBinary(
      const lir::BinaryInstr& binary, lir::TypeId result_type, llvm::Value* out)
      -> diag::Result<OperandValue>;
  // An operator carried out by the library's `entry`.
  auto LowerEntryBinary(
      const lir::BinaryInstr& binary, const EntryCall& entry,
      lir::TypeId result_type, llvm::Value* out) -> diag::Result<OperandValue>;
  auto LowerMachineBinary(
      const lir::BinaryInstr& binary, lir::Signedness signedness)
      -> diag::Result<llvm::Value*>;
  auto LowerIdentityComparison(
      const lir::BinaryInstr& binary, lir::TypeId result_type)
      -> diag::Result<OperandValue>;
  auto LowerRealBinary(const lir::BinaryInstr& binary, lir::TypeId result_type)
      -> diag::Result<OperandValue>;
  // The one-bit value of `type` a comparison answers, whose planes `answer`
  // states.
  auto ComparisonAnswer(Planes answer, lir::TypeId type) -> OperandValue;
  // The same of a comparison that is always true or false, as the machine
  // boolean `holds` says.
  auto KnownComparisonAnswer(llvm::Value* holds, lir::TypeId type)
      -> OperandValue;
  auto LowerUnary(
      const lir::UnaryInstr& unary, lir::TypeId result_type, llvm::Value* out)
      -> diag::Result<OperandValue>;
  auto LowerMachineUnary(const lir::UnaryInstr& unary)
      -> diag::Result<llvm::Value*>;
  auto LowerCast(const lir::CastInstr& cast, const DestinationRef& destination)
      -> diag::Result<OperandValue>;
  // The body a table of bodies holds at `slot`.
  auto BodyAt(llvm::Value* table, std::uint64_t slot) -> llvm::Value*;

  // The value `operand` names: itself, or the address of one lying in storage.
  auto LowerOperand(const lir::Operand& operand) -> diag::Result<OperandValue>;
  // The same of an operand whose type holds it in one register -- a machine
  // value, a real, an address -- as clang's `EmitScalarExpr` answers one.
  auto LowerScalarOperand(const lir::Operand& operand)
      -> diag::Result<llvm::Value*>;
  // The value `operand` names as a call hands it over where it crosses as
  // `mode`: an immediate that does not cross in registers is handed as where it
  // lies.
  auto LowerArgument(const lir::Operand& operand, const PassMode& mode)
      -> diag::Result<OperandValue>;

  // Whether this body's call protocol is the coroutine one. Such a body is
  // emitted with LLVM coroutine intrinsics and split into a resumable form by
  // the coroutine passes; the state machine and the frame are theirs, not this
  // emitter's.
  [[nodiscard]] auto IsCoroutine() const -> bool;

  // Emits the coroutine ramp (promise, identity, frame allocation, begin, the
  // promise built) into the entry block, and makes the shared final-suspend,
  // cleanup, and end blocks a coroutine body returns through, to be branched to
  // from anywhere in the body.
  void OpenCoroutine();
  // Emits those shared blocks, which the whole body runs before.
  void CloseCoroutine();
  // The size of the coroutine's frame, which is known once the coroutine passes
  // have laid it out.
  auto CoroutineFrameSize() -> llvm::Value*;

  // Emits a suspension: save, `llvm.coro.suspend`, and the switch that resumes
  // at `resume`, returns to the caller, or -- where the execution is ended
  // rather than run again -- enters `abandoned`, which runs what the scopes
  // open here owe before the frame goes.
  void EmitCoroutineSuspend(
      llvm::BasicBlock* resume, llvm::BasicBlock* abandoned, bool is_final);

  // What an address of `address_type` may be used for: a read-only pointer
  // only reads, and every other address may be written through.
  auto AccessGranted(lir::TypeId address_type) const -> PlaceAccess;
  // The planes of `position`, which has to be stated as the position type
  // every ordinal of the layer above is brought to.
  auto PositionPlanes(const OperandRef& position) -> Planes;
  // Where the element `position` names lies in the fixed-size unpacked array
  // lying at `array`: arithmetic on where the array lies. A position naming no
  // element reaches what the array's type answers for one (LRM 7.4.5), the
  // element default for a read and storage no read reaches for a write.
  auto ArrayElementAddress(
      lir::TypeId array_type, llvm::Value* array, const OperandRef& position,
      const StepWithinArray& step) -> diag::Result<llvm::Value*>;
  // Where a position naming no element reads or writes, which `entry` asks
  // the library of the element type.
  auto CallNoElement(const EntryCall& entry) -> diag::Result<llvm::Value*>;
  // The address a place names. The base contributes the storage the chain
  // starts from, either a place local's own frame slot or the referent of a
  // reference value, and each further step walks one projection.
  auto ResolvePlaceAddress(const lir::Place& place, PlaceAccess access)
      -> diag::Result<llvm::Value*>;
  auto LowerConstOperand(const lir::ConstOperand& constant) -> OperandValue;
  // Storage holding `constant` that lasts as long as the instruction.
  auto LocationOfConstant(const lir::ConstOperand& constant) -> llvm::Value*;
  // The bytes of `constant`, a value of the design, written at `out`.
  void StoreConstant(const lir::ConstOperand& constant, llvm::Value* out);
  auto LowerTerminatorInto(const lir::Terminator& terminator)
      -> diag::Result<void>;

  // Where the value `storage` holds lies, or nothing where what `held` states
  // is storage that hands its contents out through its own access.
  auto HeldContentsAt(
      llvm::Value* storage, const runtime::HeldContents& contents)
      -> llvm::Value*;
  auto HeldAt(llvm::Value* storage, support::DeclaredMemberStorage held)
      -> std::optional<llvm::Value*>;
  // Appends to `args` the arguments `operands` cross as, and to `arranged`
  // how each crosses. They are what selects a part of a value, so they follow
  // the value an entry acts on, and each is read the way `readings` says the
  // operand after that value is.
  auto SelectorArgs(
      std::span<const lir::Operand> operands, std::span<const PassMode> modes,
      std::vector<LlvmArgAbi>& arranged, std::vector<llvm::Value*>& args)
      -> diag::Result<void>;

  // The type of an operand, and the value domain a library entry is chosen by.
  [[nodiscard]] auto OperandType(const lir::Operand& operand) const
      -> lir::TypeId;
  [[nodiscard]] auto DomainOf(lir::TypeId type) const
      -> diag::Result<support::ValueDomain>;
  // Where the contents of the wrapper at `wrapper` lie.
  auto ContentsOf(
      support::ValueDomain domain, support::LibraryDecl declared,
      llvm::Value* wrapper) -> llvm::Value*;
  // Where the value the value cell at `cell` holds lies, which is not the
  // cell's own address for every domain.
  auto ValueCellContents(support::ValueDomain domain, llvm::Value* cell)
      -> llvm::Value*;

  // The address of the storage a member step reaches. A class's storage extends
  // its base's, so the step names the class that declares the member beside the
  // slot that class gave it, and the member sits at the offset that class's
  // layout gave the slot.
  auto MemberStorage(llvm::Value* owner, const lir::StatedMemberRef& member)
      -> diag::Result<llvm::Value*>;

  auto OpenedReferent(llvm::Value* reference, lir::TypeId type) -> llvm::Value*;

  CodeGenModule* module_;
  lir::FunctionId id_;
  const lir::Function* fn_;
  llvm::Function* value_;
  llvm::IRBuilder<> builder_;
  TargetLowering lowering_;
  CallArranger arranger_;
  // Whether this body states where its frame storage is in use. A coroutine's
  // always does, as clang's do, since splitting the body keeps across a
  // suspension whatever storage may be in use there, at every level.
  bool should_emit_lifetime_markers_;
  // Where the call being lowered goes on from, while that call is one that can
  // depart; nothing while what is lowered continues in place.
  std::optional<InvokeDest> invoke_dest_;
  // What names each local: its value for a transient, and where its storage
  // lies for one naming storage.
  std::unordered_map<lir::LocalId, OperandValue> values_;
  // The storage each transient made in storage was given, which outlasts a call
  // that is unwound out of before it makes the value.
  std::unordered_map<lir::LocalId, llvm::Value*> transient_storage_;
  // The frame storage only the instruction being lowered names.
  std::vector<llvm::Value*> lifetime_ends_after_instr_;
  std::vector<llvm::BasicBlock*> blocks_;
  // The landing pad each cleanup block is entered through, by block, made the
  // first time a call unwinds there.
  std::vector<llvm::BasicBlock*> landing_pads_;
  std::vector<bool> ends_in_taking_;
  llvm::Value* exception_slot_ = nullptr;
  // Where frame storage is allocated: the end of the code the body opens with,
  // ahead of its first statement.
  llvm::Instruction* frame_storage_point_ = nullptr;
  // A coroutine body's ramp state: the coroutine identity (which names the
  // frame to release and the promise it holds), its handle, and that promise,
  // plus the blocks every suspension and return funnels through. The frame's
  // layout and the resume state machine are the coroutine passes' to
  // synthesize, never this emitter's.
  llvm::Value* coro_id_ = nullptr;
  llvm::Value* coro_handle_ = nullptr;
  llvm::Value* coro_promise_ = nullptr;
  llvm::BasicBlock* coro_final_ = nullptr;
  llvm::BasicBlock* coro_cleanup_ = nullptr;
  llvm::BasicBlock* coro_end_ = nullptr;
};

}  // namespace lyra::backend::llvm_backend
