#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <variant>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lowering/mir_to_lir/cleanups.hpp"
#include "lyra/lowering/mir_to_lir/unit_lowerer.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::mir_to_lir {

// Lowers one MIR callable body -- a method, a class constructor, or a closure's
// invoke -- into a LIR function. Structured control flow becomes a CFG, and
// expression trees become instruction streams: each MIR expression node becomes
// one LIR assignment putting its value where its destination says -- a
// transient the parent reads as an operand, or storage it is made in. A
// source-level place -- a member, an automatic local
// -- becomes a LIR place, and the use decides whether it is read, written, or
// addressed.
class FunctionLowerer {
 public:
  FunctionLowerer(
      UnitLowerer& unit, const mir::CallableCode& code, std::string name);
  // Lowers a closure's invoke. Its signature leads with the receiver naming the
  // storage the captures live in, and the body reads each of them as a member
  // of it.
  FunctionLowerer(UnitLowerer& unit, mir::ClosureId closure, std::string name);
  auto Run() -> diag::Result<lir::Function>;

 private:
  // The function, its signature and its body, built once what the work is on
  // has been said, so a failure anywhere in them is reported in that function.
  auto Lower() -> diag::Result<lir::Function>;

  // The branch targets of one statement a `break` leaves: a loop, which a
  // `continue` inside it also transfers to the next pass of, or a labeled
  // block, which it does not. A labeled statement is the target of a break
  // naming it from any depth. `scope_depth` is how many scopes were open where
  // the statement began, so a branch out of it runs the cleanups of exactly the
  // ones it leaves.
  struct BreakableScope {
    std::optional<mir::LabelId> label;
    std::optional<lir::BlockId> continue_target;
    lir::BlockId break_target{};
    std::size_t scope_depth{};
  };

  // One scope open where the body is being lowered, innermost last. A scope
  // owes a cleanup, or owed one whose end was since handed on, or is a boundary
  // a way out meets: a region, whose handler takes what unwinds into it, or the
  // code of a cleanup, which a cleanup leaves only by running to its end.
  struct Owed {
    CleanupId cleanup;
  };
  struct PassedOn {};
  // The block that runs a region's handler, and the storage the handler binds
  // what it received to. The top of a body entered as a coroutine is one too,
  // around the whole body, as a C++ coroutine's body is a `try` whose handler
  // hands what escaped to its promise.
  struct Region {
    lir::BlockId handler{};
    lir::ValueId caught{};
  };
  struct NoWayOut {};
  using ScopeEntry = std::variant<Owed, PassedOn, Region, NoWayOut>;

  // A scope open where the body is being lowered, kept on one stack in the
  // order they nest, which is the order a way out meets them. What a way out
  // from inside it runs is a node of the cleanup tree; the node unwinding
  // enters here, and the one each ordinary way out going to a block enters, are
  // kept with the scope so that later ways out find them without walking
  // outward. They are found again the same way if lost, since a node is made
  // once for its cleanup and continuation.
  struct ExitNode {
    lir::BlockId target;
    CleanupNodeId node;
  };
  struct StackedScope {
    ScopeEntry entry;
    std::optional<CleanupNodeId> unwind_node;
    std::vector<ExitNode> exit_nodes;
  };

  // Where a source local's storage is. A cell MIR declared lies among the
  // body's variables, and the binding names it by its address there, taken
  // where its declaration begins it. Any other local is a slot of the body's
  // own frame.
  //
  // Nothing about what the body does with the local is consulted. The two
  // follow from the declared type alone, so a local's storage is settled where
  // the declaration is read.
  struct PlaceBinding {
    lir::ValueId slot;
  };
  struct CellBinding {
    lir::Operand cell;
  };
  using LocalBinding = std::variant<PlaceBinding, CellBinding>;

  // What entering one class's constructor takes: the type the object it runs on
  // is opened as, and the callee. Both are answered from the class's identity
  // alone, so a class this unit compiles and one another unit declares differ
  // in where each answer is read and in nothing after.
  struct EnteredConstructor {
    lir::TypeId object_type;
    lir::CallTarget callee;
  };
  auto ConstructorOf(mir::ClassId cls) -> EnteredConstructor;

  // Enters the constructor of `cls` on the object the storage `object` holds,
  // already created whole, with `arguments` after the object -- which is how a
  // value the program builds and an instance of the design hierarchy alike are
  // constructed.
  auto EnterConstructor(
      mir::ClassId cls, const lir::Operand& object,
      std::vector<lir::Operand> arguments) -> diag::Result<void>;

  // A block is an extent: what its declarations bind ends where it does. Its
  // statements run in order.
  auto LowerBlockInto(const mir::Block& block) -> diag::Result<void>;
  auto LowerStatementsInto(const mir::Block& block) -> diag::Result<void>;
  // A block expression's extent ends once the value it yields is made, as
  // rustc builds a block's tail into its destination before popping its
  // scopes, so that value is carried out of the extent first: one only lent
  // is copied, and the end owed for one it made is owed by the extent around
  // it.
  auto LowerBlockExpr(const mir::Block& scope, mir::ExprId value)
      -> diag::Result<lir::Operand>;
  auto LowerBlockExprInto(
      const mir::Block& scope, mir::ExprId value,
      const lir::Destination& destination) -> diag::Result<void>;
  // Closes the extent above `depth` once a block expression's value `yielded`
  // is made. Where that extent owes the value's end, the extent around it owes
  // it from here.
  auto CloseExtentYielding(std::size_t depth, const lir::Operand& yielded)
      -> diag::Result<void>;
  auto LowerStmtInto(const mir::Block& block, const mir::Stmt& stmt)
      -> diag::Result<void>;
  // An expression a statement evaluates for itself, which is a full-expression:
  // every value made while evaluating it ends when it is done (C++
  // [class.temporary]; Rust's temporary scopes). What it yields is read by
  // nothing.
  auto LowerDiscardedInto(const mir::Block& block, mir::ExprId id)
      -> diag::Result<void>;
  // A declaration: a cell begins here and the initialization that follows
  // fills it; any other local's initializer is a full-expression whose value
  // the frame slot takes, and a local with none is a frame slot holding no
  // value yet. Each ends with the enclosing block.
  auto DeclareLocal(
      const mir::Block& block, mir::LocalId local,
      std::optional<mir::ExprId> init) -> diag::Result<void>;
  // Ends every value owed above `depth` that no way out has already ended, and
  // forgets them. A block that control left by a statement of its own has had
  // them ended on that way out, and a way out never returns here.
  auto CloseExtent(std::size_t depth) -> diag::Result<void>;
  // `value` handed on, the end this body owed for it going with it. Only a
  // value this body owns is handed on.
  auto HandOn(lir::Operand value) -> lir::Operand;
  // `value` as a callee takes it: a move-only one is handed over, its end going
  // with it, and any other is lent.
  auto LendOrHandOn(lir::Operand value) -> lir::Operand;
  // What the scope at `index` owed is owed no longer, from here on: its value
  // went to whoever holds it now, or the storage it was to give back holds
  // what it was allocated for.
  void PassEndAt(std::size_t index);
  // The slot whose end the scope at `index` owes holds a box whose contents
  // went to whoever holds them now, so from here on the scope owes only the
  // box's storage back, as rustc's drop of a `Box` whose contents were moved
  // out deallocates it and ends nothing.
  void OweOnlyStorageAt(std::size_t index);
  // The value whose end the scope at `index` owes was moved out of the bytes it
  // was made in, so from here on the scope owes only those bytes' end where
  // they are the body's own, as rustc keeps a moved-from temporary's
  // `StorageDead` where its scope ends and states none for an argument.
  void OweOnlyBytesAt(std::size_t index);
  // `value` as a transient defined by it takes it: one this body was lent and
  // can copy is copied, so the transient is a value of its own, and any other
  // is moved, its end and the bytes it lies in going with it.
  auto ConsumeIntoTransient(lir::Operand value) -> lir::Rvalue;
  // `value` put where `destination` says. Storage holding nothing yet takes a
  // value this body was lent and can copy by a copy, and any other by
  // relocation, its end going with it while the bytes it leaves stay owed to
  // the scope that made them, as rustc's `consume_by_copy_or_move` answers
  // `Operand::Copy` or `Operand::Move`.
  void AssignFrom(lir::Destination destination, lir::Operand value);
  // The scope owing the end of `value`, where this body made it and still owes
  // that end, and nothing otherwise.
  [[nodiscard]] auto OwedEndAt(const lir::Operand& value) const
      -> std::optional<std::size_t>;
  // The scope owing the end of the value `local`'s frame slot holds, where
  // that end is still owed, and nothing otherwise.
  [[nodiscard]] auto OwedEndOfLocal(mir::LocalId local) const
      -> std::optional<std::size_t>;
  // Whether a value of `type` is owed an end by whatever holds it: ending it
  // does something. One whose end does nothing is only its bytes, which a move
  // copies and the frame ends, so nothing holding it owes or hands on an end,
  // as rustc schedules no drop for a type that needs none.
  [[nodiscard]] auto NeedsEnd(lir::TypeId type) const -> bool;
  // Whether `value` is one this body has no end owed for here and can copy,
  // so what takes it gets a value of its own rather than the storage it was
  // read from: one this body was only lent, or one whose end does nothing,
  // whose copy is its bytes.
  [[nodiscard]] auto IsConsumedByCopy(const lir::Operand& value) const -> bool;
  // States the end of an owned value.
  void EmitValueEnd(lir::Operand value);
  // States that the bytes the frame keeps for `of` come into use, or go out
  // of it.
  void MarkStorage(lir::StorageInstr::Op op, lir::ValueId of);
  // Runs one kind of cleanup where the code stands: a value's end and its bytes
  // going out of use, the end of what a place holds, a slot's bytes going out
  // of use, a variable's end, or storage given back.
  void EmitCleanup(const EndValue& end);
  void EmitCleanup(const EndValueAt& end);
  void EmitCleanup(const StorageDead& dead);
  void EmitCleanup(const EndVariable& end);
  void EmitCleanup(const ReleaseStorage& release);
  auto LowerIfInto(const mir::Block& block, const mir::IfStmt& stmt)
      -> diag::Result<void>;
  auto LowerSwitchInto(const mir::Block& block, const mir::SwitchStmt& stmt)
      -> diag::Result<void>;
  auto LowerBlockStmtInto(const mir::Block& block, const mir::BlockStmt& stmt)
      -> diag::Result<void>;
  auto LowerForInto(const mir::Block& block, const mir::ForStmt& stmt)
      -> diag::Result<void>;
  auto LowerWhileInto(const mir::Block& block, const mir::WhileStmt& stmt)
      -> diag::Result<void>;
  auto LowerDoWhileInto(const mir::Block& block, const mir::DoWhileStmt& stmt)
      -> diag::Result<void>;
  auto LowerBreakInto(const mir::BreakStmt& stmt) -> diag::Result<void>;
  auto LowerContinueInto() -> diag::Result<void>;
  auto LowerReturnInto(const mir::Block& block, const mir::ReturnStmt& stmt)
      -> diag::Result<void>;
  auto LowerTryInto(const mir::Block& block, const mir::TryStmt& stmt)
      -> diag::Result<void>;
  auto LowerFinallyInto(const mir::Block& block, const mir::FinallyStmt& stmt)
      -> diag::Result<void>;

  // Opens a scope owing `cleanup` on every way out of it, innermost.
  void OpenScope(Cleanup cleanup);
  // Opens a region, whose handler takes what unwinds into it, innermost.
  void OpenScope(Region region);
  // Forgets every scope above `depth`.
  void PopScopesTo(std::size_t depth);
  // Runs `cleanup` where the code stands.
  auto RunCleanup(const Cleanup& cleanup) -> diag::Result<void>;
  // The value or slot whose end `cleanup` is, by which it is found, and nothing
  // for any other cleanup.
  [[nodiscard]] static auto OwedValueOf(const Cleanup& cleanup)
      -> std::optional<lir::ValueId>;
  // The cleanup the scope at `index` still owes, or nothing where it is a
  // boundary or its cleanup's end was handed on.
  [[nodiscard]] auto OwedAt(std::size_t index) const -> const Cleanup*;
  // Runs the cleanup of every scope open between here and `depth`, innermost
  // first. An extent falling off its end runs them in place.
  auto RunCleanupsDownTo(std::size_t depth) -> diag::Result<void>;
  // Where a way out from here to `target`, which stands at `depth` of the
  // scopes, enters what it owes. Two ways out owing the same on the way to one
  // target enter one node, however many of them there are.
  auto ExitEntryAt(lir::BlockId target, std::size_t depth)
      -> diag::Result<lir::BlockId>;
  // The node that runs `cleanup` and goes on to `next`, made with its block the
  // first time a way out needs it, or `next` itself where the cleanup runs
  // nothing on that way out: its code is empty, or it ends a slot's bytes and
  // the way out leaves the body, which ends every byte of its frame.
  auto NodeFor(CleanupId cleanup, CleanupNodeId next)
      -> diag::Result<CleanupNodeId>;
  // Ends the body being left where it stands, once what it owed has run.
  auto AbandonBlock() -> lir::BlockId;
  // Returns from the body, once what it owed has run.
  auto ReturnBlock() -> lir::BlockId;
  // Goes on unwinding out of the body, once what it owed has run: the one block
  // every way out doing so ends at, a chain of what is owed or what a taking
  // point does not take.
  auto UnwindResumeBlock() -> lir::BlockId;
  // Lowers a cleanup's own code, on whichever way out reached it, with none of
  // the body's scopes open: its one scope is a boundary no way out passes, so
  // nothing the code does can lead back into a scope around it, the cleanup's
  // own included, and a way out asked for inside it is refused at once.
  auto LowerCleanupInto(const RunFinally& cleanup) -> diag::Result<void>;
  // Hands control back to the scheduler where `park` holds, the body going on
  // in one block either way: where it suspended and is resumed, and where it
  // did not have to. Being ended rather than run again is a way out of every
  // scope open here, so the second way out runs all of their cleanups and then
  // ends the body; the source spells none of it, which is why it is built from
  // what is owed rather than from a statement.
  auto SuspendIf(lir::Operand park) -> diag::Result<void>;
  // Carries `effect`, the departure a handler received, on outward: a region
  // that declined it is not where it was going, and what a further handler
  // tests is the target it names. Reached only from a handler, which is the
  // only place one is held.
  auto LeaveCarrying(lir::Operand effect) -> diag::Result<void>;
  // Where an execution regains control: asks the runtime whether it has been
  // told to stop -- a target it is inside was disabled while it was away, its
  // own termination is owed, or it ended the run -- and leaves carrying the
  // effect that names whichever it was. The comparison is the runtime's; what
  // crosses is its answer, because a simulated process cannot be made to run
  // code partway through a statement of the design.
  //
  // Which targets an execution is inside is the execution's own state, not the
  // body's: an activity spawned or enabled inside a target is enclosed by it
  // (LRM 9.6.2) while its body may state no region at all, so the question is
  // asked wherever control returns rather than only where a body nests one.
  auto TakeDepartureIfDue() -> diag::Result<void>;
  // Emits a call that, unwound out of, goes to `unwind`, a cleanup block of
  // this body, as well as returning. What the call answers goes where
  // `destination` says.
  void EmitInvoke(
      lir::CallInstr call, lir::Destination destination, lir::BlockId unwind);
  // Where unwinding from a call about to be made here goes in this body: the
  // first block of what the open scopes owe, ending at the innermost region's
  // taking point or on out of the body, or none where nothing would run on
  // the way out. Every call owing the same shares one, as clang's calls of
  // one scope share a landing pad. `unmade` is the value the call would have
  // made, where it makes one whose bytes a frame keeps; their going out of use
  // is that call's own, ahead of what the scopes owe.
  auto UnwindDestinationHere(std::optional<lir::ValueId> unmade)
      -> diag::Result<std::optional<lir::BlockId>>;
  // The node unwinding from where `depth` scopes are open enters: what they
  // owe, ending at the innermost region's taking point, or past every scope
  // on out of the body.
  auto UnwindNodeAt(std::size_t depth) -> diag::Result<CleanupNodeId>;
  // Where a call that can be unwound out of, whose way out goes through
  // `node`, names unwinding to in this body: none in a function where nothing
  // is left to run, as rustc's `UnwindAction::Continue`. A coroutine's body is
  // an execution, every way out of which its body states by a terminator of
  // its own, so unwinding out of one always goes to the block that says so.
  auto UnwindDestinationOf(CleanupNodeId node) -> std::optional<lir::BlockId>;
  // The block a way out reaching `node` enters: the node's own, or for the
  // unwind resume root the body's one block that resumes unwinding.
  auto EntryOf(CleanupNodeId node) -> lir::BlockId;
  // A way out reaching the boundary that stands over a cleanup's own code would
  // leave that code before its end, which nothing a cleanup holds may do; the
  // unit's verification refuses such a cleanup, so reaching one here is a
  // compiler bug. `how` says how the code would be left.
  static void RefuseLeavingCleanupCode(
      const ScopeEntry& entry, std::string_view how);
  // Ends unwinding at a region's taking point, the block its scope named: the
  // runtime is asked what arrived, into the region's `caught`, and anything not
  // the design's goes on to what the scopes outside the region owe. The
  // handler's own code follows, in an ordinary block.
  auto OpenHandler(const Region& region) -> diag::Result<void>;
  // The handler of the region a coroutine's whole body stands in: what arrived
  // completes the execution, as a departure.
  auto EmitCoroutineHandler(const Region& top) -> diag::Result<void>;
  auto CurrentRuntime() -> lir::Operand;
  // The address of this body's promise, which a step of the coroutine protocol
  // is handed to say which coroutine it acts on. The promise is the runtime's
  // object, so the address names storage nothing here reads.
  auto Promise() -> lir::Operand;

  // Reads a value out of an expression, as rustc's `as_operand`. An expression
  // naming storage that has no value of its own -- a cell -- has no reading,
  // and is rejected here.
  auto LowerExpr(const mir::Block& block, mir::ExprId id)
      -> diag::Result<lir::Operand>;
  // A value made where it lies, read as an operand: made in a slot of its own,
  // a value of `type`, and moved out of it, the slot owing only its bytes from
  // there, as rustc's `as_operand` makes such a value by `as_temp` and answers
  // `Operand::Move` of the temporary.
  auto LowerAsTemp(const mir::Block& block, mir::ExprId id, lir::TypeId type)
      -> diag::Result<lir::Operand>;
  // What computes an expression's value, as rustc's `as_rvalue`: the one step
  // that makes it, or the value read or made elsewhere, consumed.
  struct TypedRvalue {
    lir::TypeId type;
    lir::Rvalue value;
  };
  auto LowerRvalue(const mir::Block& block, mir::ExprId id)
      -> diag::Result<TypedRvalue>;
  // The value `operand` makes, read as a value of `type`: the one value seen
  // another way, so one with no copy goes on to the new type with its end.
  auto LowerReadAsAnother(
      const mir::Block& block, mir::ExprId operand, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // An expression's value put where `destination` says, as rustc's
  // `expr_into_dest`: a call and the step that makes a value make it there.
  auto LowerExprInto(
      const mir::Block& block, mir::ExprId id,
      const lir::Destination& destination) -> diag::Result<void>;
  // The readings of `ids`, in order. An instruction taking a list of them
  // composes these operands; the walk over the list is not each caller's.
  auto LowerEachExpr(const mir::Block& block, std::span<const mir::ExprId> ids)
      -> diag::Result<std::vector<lir::Operand>>;
  // Passes an expression to a callee: a cell crosses as its address, every
  // other value as itself. This is the one use context that addresses a place
  // without an explicit address-of in the source IR.
  auto LowerArgument(const mir::Block& block, mir::ExprId id)
      -> diag::Result<lir::Operand>;
  // Where a place holding a value of `type` is, reached the way a write reaches
  // it: an element a write makes by being written is made here, where a read
  // would find none.
  auto AddressOf(lir::Place place, lir::TypeId type) -> lir::Operand;
  // Every operand a call answering a value of `result` carries, in the order
  // the boundary takes them. The object the call dispatches on leads, because
  // that boundary takes what an operation acts on as its first parameter,
  // whichever way the library declares the entry to a call site that writes it
  // out.
  auto LowerCallOperands(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId result)
      -> diag::Result<std::vector<lir::Operand>>;
  // Whether the body `callee` names takes the object a call enters it on by
  // the object's address, which its receiver binding being a borrowed pointer
  // says; one owning what it points at takes the object over instead.
  [[nodiscard]] auto TakesItsReceiverByAddress(const mir::Callee& callee) const
      -> bool;
  auto LowerPlace(const mir::Block& block, mir::ExprId id)
      -> diag::Result<lir::Place>;
  // The storage a reference names, or why the referent has none. Whether a
  // referent has storage is the target's own fact, so the place side owns that
  // answer and a use in value position reads it.
  auto ReferencePlace(const mir::ReferenceTarget& target, mir::TypeId type)
      -> diag::Result<lir::Place>;
  // The value a name of something that is no storage stands for: a constant,
  // a function's address.
  auto ReferenceValue(const mir::ReferenceTarget& target, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // The storage a capability wrapper stands for. A wrapper that is itself
  // storage continues the chain that reached it; one that refers to storage
  // elsewhere opens a new chain at what it refers to. Naming that storage is
  // what a write descending into it and a reference lent over it both ask for,
  // and asking it here once is what keeps the two from disagreeing about where
  // the contents live.
  auto WrapperContentsPlace(const mir::Block& block, mir::ExprId wrapper)
      -> diag::Result<lir::Place>;
  // The word a wrapper that refers elsewhere holds, as rustc's `as_operand`
  // makes an operand of either kind of expression. MIR names the wrapper as a
  // value it read, or as the place it lies in where a member is reached on it
  // or an owner is reached through, as C++ enters `operator*` on the object.
  auto WrapperOperand(const mir::Block& block, mir::ExprId wrapper)
      -> diag::Result<lir::Operand>;
  // Where a write lands: the part `designation` names, whose value from before
  // the write the write keeps (LRM 4.3), named as the storage a store writes
  // into. `value` is what the part holds.
  auto Land(lir::Operand designation, lir::TypeId value)
      -> diag::Result<lir::Place>;
  // The address of storage holding a value of `value`.
  auto AddressType(lir::TypeId value) -> lir::TypeId;
  // The place the element `element` reaches lies in: the place holding its
  // receiver, then the step to the element, the receiver evaluated before the
  // coordinates.
  auto ElementPlace(const mir::Block& block, const mir::CallExpr& element)
      -> diag::Result<lir::Place>;
  // The step a call reaching a part takes into the value it is taken on.
  auto PartStep(const mir::Block& block, const mir::CallExpr& part)
      -> diag::Result<lir::Projection>;
  // The place bits of `receiver` are a step of: the value a write in progress
  // designates, through the designation, which hears which bits a store moves;
  // and otherwise the place `receiver` names, or holds its value in.
  auto SliceReceiverPlace(const mir::Block& block, mir::ExprId receiver)
      -> diag::Result<lir::Place>;
  // The place the value `id` evaluates to is reached in. An expression naming
  // storage names its place, and a constant of the unit the read-only storage
  // it lies in; any other value is held in a slot of this frame for the rest
  // of the full-expression, which is then its place.
  auto PlaceHolding(const mir::Block& block, mir::ExprId id)
      -> diag::Result<lir::Place>;
  // A slot of this frame holding `value` for the rest of the full-expression.
  auto HeldInSlot(lir::Operand value, lir::TypeId type) -> lir::ValueId;
  // The step `field` takes off the place of its receiver: a member an object
  // or a closure declares, or a component where its product's type lays it.
  auto FieldStep(const mir::FieldRef& field) -> lir::Projection;
  // The value `place` holds, read where it lies: the one way a place stands
  // as a value, under a copy and a move alike. A cell is address-only and holds
  // no value a reader can take out of it, so a place whose own type is one is
  // rejected: what such a reader wants is what the cell holds, which is a
  // dereference and names a different place.
  auto LowerRead(const mir::Block& block, mir::ExprId place)
      -> diag::Result<lir::Operand>;
  // Reduces an expression to the machine boolean a conditional branch tests.
  auto LowerCondition(const mir::Block& block, mir::ExprId id)
      -> diag::Result<lir::Operand>;

  // A call, what it answers put where `destination` says.
  auto LowerCallInto(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId type,
      const lir::Destination& destination) -> diag::Result<void>;
  // Emits a call to a resolved callee, followed by what its ending leaves: the
  // statement after it for one that returns, the first block of what is owed
  // as well for one that can be unwound out of where something is, and
  // nothing at all for one that only unwinds.
  auto EmitCallTo(
      lir::CallTarget target, std::vector<lir::Operand> args,
      lir::TypeId result_type) -> diag::Result<lir::Operand>;
  // The same, with what the call answers put where `destination` says, as a
  // call in rustc's MIR names its `destination`.
  auto CallInto(
      lir::CallTarget target, std::vector<lir::Operand> args,
      lir::Destination destination) -> diag::Result<void>;
  // Says what a call reaches. A callee named outright resolves to its identity
  // with nothing evaluated; one that is a code address the program computed
  // resolves by lowering that address, which is why this reaches the block.
  auto LowerCallTarget(const mir::Block& block, const mir::Callee& callee)
      -> diag::Result<lir::CallTarget>;
  // Awaits an execution the runtime drives: hands it this one's thread, parks
  // where it did not settle in the same instant, and takes the value it
  // completed with. What ends this wait is a second body reaching its own end
  // (LRM 13.3), not a wakeup source this one armed, so nothing is registered.
  auto LowerCoroutineAwait(
      const mir::Block& block, const mir::AwaitExpr& await, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // Drives an execution to its end where it stands, rather than waiting for it:
  // the frame asking is a foreign one that cannot be parked, so the runtime
  // carries it until the body is done (LRM 35.8). The value the body completes
  // with is taken as an awaited one is.
  auto LowerDriveToCompletion(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // Takes the thread back from `execution`, which has completed, and the value
  // of `type` it completed with, as a C++ awaiter's `await_resume` does.
  auto AwaitResume(const lir::Operand& execution, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // Allocates the storage a new-expression owns, initializes it from the
  // initializer, and hands it to `owner`, the type that owns it from there
  // (LRM 8.3, 8.7).
  auto LowerNew(
      const mir::Block& block, const mir::NewExpr& allocation,
      mir::TypeId owner) -> diag::Result<lir::Operand>;
  // A placement new-expression: storage from the allocation function it names,
  // which owns it, or where the reserved placement form's one argument points,
  // initialized from the initializer and answered as it is; and the call of
  // that allocation function, handed the placement arguments `arguments` and
  // then the size and the alignment of a value of `held`.
  auto LowerPlacementNew(
      const mir::Block& block, const mir::NewExpr& allocation, lir::TypeId held)
      -> diag::Result<lir::Operand>;
  auto Allocated(
      const mir::NewExpr& allocation, std::vector<lir::Operand> arguments,
      lir::TypeId held) -> diag::Result<lir::Operand>;
  // An object of `object_type` created whole, which runs none of the design's
  // code, and held by `owner` from there: where it lies, and the hold.
  struct CreatedObject {
    lir::Operand storage;
    lir::Operand held;
  };
  auto EmitObjectCreation(lir::TypeId object_type, mir::TypeId owner)
      -> diag::Result<CreatedObject>;
  // A new-expression of an object: its construction's arguments, then the
  // object created whole and held by `owner`, then its constructor entered on
  // it (LRM 8.7, 8.29).
  auto LowerObjectNew(
      const mir::Block& block, const mir::Expr& initializer, mir::TypeId owner)
      -> diag::Result<lir::Operand>;
  // A new-expression of a variable's cell: storage allocated, the cell built
  // there empty and held by `owner`, as a body builds its variable where the
  // declaration is reached, its value written by what follows.
  auto LowerCellNew(const mir::Expr& initializer, mir::TypeId owner)
      -> diag::Result<lir::Operand>;
  // The address of heap storage for one value of `held`, which nothing holds
  // yet, from `operator new`.
  auto AllocateStorage(lir::TypeId held) -> lir::Operand;
  // A reference is the address of the storage its referent lives in, carrying
  // which of the two kinds that storage is. One built over a reference denotes
  // the storage at the end of the chain rather than binding afresh, so it
  // carries what it was handed (LRM 23.3.3.2).
  auto LowerReferenceBind(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // A reference into the receiver of `call` -- an element read or written,
  // as rustc's `Index::index` and `IndexMut::index_mut` answer one -- is the
  // address of the part where it lies, taken at the reference's own
  // mutability, which is what asks the step for a read or for a write.
  auto LowerReferenceIntoReceiver(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // A reference to what a capability wrapper holds: the address of the
  // storage the wrapper represents.
  auto LowerReferenceToContents(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // A reference to a property of an object (LRM 13.5.2), the call naming the
  // property as its part: the runtime entry takes what holds the storage and
  // where the storage is, both of which are the one object reached once.
  auto LowerPropertyReference(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // The address of the object `reaches` reaches, as the library takes an
  // object -- `&*reaches` seen as the part every object starts with -- whether
  // it is a class handle, a pointer, or a write in progress into the object.
  auto ObjectAddress(const mir::Block& block, mir::ExprId reaches)
      -> diag::Result<lir::Operand>;
  auto LowerAssign(const mir::Block& block, const mir::AssignExpr& assign)
      -> diag::Result<lir::Operand>;
  // A run of elements written on the array a write in progress designates
  // (LRM 7.6), by `target`, the array type's slice write: the designation
  // opened once, the body handed the part where it lies, nothing of it kept,
  // and the write told the positions the body answers it changed, which is
  // what this answers too.
  auto LowerRunWrittenOnDesignation(
      const mir::Block& block, const mir::CallExpr& call,
      const mir::TypeOperationTarget& target, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  // A method that changes the object it is applied to. The entry changes the
  // object where it lies, and answers with whatever result of its own the
  // method states -- a queue pop yields the element it removed (LRM 7.10.2.4).
  auto LowerMutatingCall(
      const mir::Block& block, const mir::CallExpr& call, mir::TypeId type)
      -> diag::Result<lir::Operand>;
  auto LowerConditionalInto(
      const mir::Block& block, const mir::ConditionalExpr& cond,
      const lir::Place& destination) -> diag::Result<void>;
  // Whether the parts `parts` of a composite, a value of `built`, are each made
  // where they lie in it: all but those of a value whose copy is its bytes and
  // whose every part is a constant the unit lays out, which is copied in at
  // once.
  [[nodiscard]] auto IsMadeInPlace(
      const mir::Block& block, std::span<const mir::ExprId> parts,
      lir::TypeId built) const -> bool;
  // The value `whole` builds from parts, `composite`, `built` or `closure`,
  // made in the storage `destination` names, which holds nothing yet, every
  // part where its position, member or capture lies, as clang emits an
  // initializer list into its destination.
  auto LowerCompositeInto(
      const mir::Block& block, const mir::Expr& whole,
      const mir::CompositeExpr& composite, const lir::Place& destination)
      -> diag::Result<void>;
  auto LowerTaggedUnionInto(
      const mir::Block& block, const mir::Expr& whole,
      const mir::TaggedUnionExpr& built, const lir::Place& destination)
      -> diag::Result<void>;
  auto LowerClosureInto(
      const mir::Block& block, const mir::Expr& whole,
      const mir::ClosureExpr& closure, const lir::Place& destination)
      -> diag::Result<void>;
  // One part of a value built from parts, and the storage it is made in.
  struct PartInit {
    mir::ExprId value;
    lir::Place into;
  };
  // Makes the parts of `whole` in order, and owes the end of each until the
  // whole is complete, then the whole's. What making a part leaves behind ends
  // once the part is made where MIR makes the part an evaluation of its own,
  // and otherwise lasts as long as the evaluation the whole stands in, since a
  // part may refer into it.
  auto MakeParts(
      const mir::Block& block, const mir::Expr& whole,
      std::span<const PartInit> parts) -> diag::Result<void>;

  // `value` computed and put where `destination` says, as rustc's
  // `push_assign`; a transient holding an owned value owes its end here.
  void Assign(lir::Destination destination, lir::Rvalue value);
  // The transient an owned value made into `destination` owes its end in, or
  // nothing where the value goes into storage, whose holder owns it.
  [[nodiscard]] auto OwningTransient(
      const lir::Destination& destination, bool makes_value) const
      -> std::optional<lir::ValueId>;
  auto NewTransient(lir::TypeId type) -> lir::ValueId;
  // `value` computed into a new transient of `type`, as rustc's `as_temp`.
  auto Emit(lir::TypeId type, lir::Rvalue value) -> lir::Operand;
  // A step that yields nothing: a write, a frame's bytes coming into or going
  // out of use, a variable ending, or a handler's extent beginning or ending.
  void EmitStatement(lir::InstrData statement);
  // What a step yielding nothing stands as where a value is wanted.
  auto VoidValue() -> lir::Operand;
  auto NewPlaceLocal(lir::TypeId type) -> lir::ValueId;
  // A new frame slot of `type`, its bytes in use from here, not yet holding a
  // value.
  auto NewLiveSlot(lir::TypeId type) -> lir::ValueId;
  // The frame slot a local that is no cell becomes, in use from here and not
  // yet holding a value.
  auto OpenLocalSlot(mir::LocalId local, lir::TypeId type) -> lir::ValueId;
  auto Load(lir::Place place, lir::TypeId type) -> lir::Operand;
  // Assigns `value`, a value of `stored`, to the one `place` holds.
  auto Store(lir::Place place, lir::Operand value, mir::TypeId stored)
      -> lir::Operand;

  // Reserves the storage this body's variables live in. Runs once, before
  // anything the body does, because a declaration reached many times is one
  // storage, and only the variable in it begins afresh.
  void ReserveVariableStorage();
  // Begins the variable `local` in its piece of that storage, binds the local
  // to it, and owes its end where the scope declaring it is left -- before its
  // initial value is made, so a way out taken while making it ends it too.
  // Returns the variable's cell.
  auto BeginVariable(mir::LocalId local) -> lir::Operand;
  // Installs a cell's representation and initial contents, the one write it
  // takes before it will accept a store.
  void InitializeCell(lir::Operand cell, lir::Operand value);
  // The place an address opens to, which is storage, reached through whatever
  // protocol that storage has rather than by loading it.
  [[nodiscard]] static auto StorageAt(lir::Operand address) -> lir::Place;
  // A block of the kind the current one is: code lowered on a way out by
  // unwinding -- a cleanup's own branches and loops -- stays on that way out.
  auto NewBlock() -> lir::BlockId;
  auto NewCleanupBlock() -> lir::BlockId;
  auto NewOrdinaryBlock() -> lir::BlockId;
  void SetCurrent(lir::BlockId id);
  void Terminate(lir::TerminatorData data);
  [[nodiscard]] auto Terminated() const -> bool;

  // Takes one parameter of the body's signature, a closure invoke's receiver
  // included: the argument it is handed. One handed over rather than lent is
  // the body's from here, and ends on every way out of the body.
  auto TakeParam(mir::LocalId param) -> lir::ValueId;
  // Binds a taken parameter's local to its argument, which needs the storage
  // the body's variables live in.
  void BindParam(mir::LocalId param, lir::ValueId argument);
  // A coroutine body stops before its first statement, so that whoever drives
  // it runs every stretch of it, the first included. Ended there, it ends what
  // it was handed and nothing else, since nothing else is open yet.
  auto EmitInitialSuspend() -> diag::Result<void>;

  UnitLowerer* unit_;
  const mir::CallableCode* code_;
  const mir::ClosureDecl* closure_;
  std::string name_;
  lir::Function fn_;
  // A block while it is being built, which is before its exit is decided. The
  // lowering reaches a block's instructions well before it knows how control
  // leaves it -- and for a block control never reaches, only the end of the
  // body settles it -- so what it accumulates is not yet a basic block and does
  // not claim to be one.
  struct OpenBlock {
    lir::BlockId id;
    std::vector<lir::Instr> instrs;
    std::optional<lir::Terminator> terminator;
    bool is_cleanup = false;
  };

  std::vector<OpenBlock> blocks_;
  lir::BlockId current_{};
  // The piece of source the innermost node being lowered names, which every
  // instruction and terminator emitted meanwhile is lowered from: the body's
  // own outside every statement of it.
  source::SpanId span_;
  std::vector<BreakableScope> breakable_scopes_;
  std::vector<StackedScope> scopes_;
  CleanupTree cleanups_;
  // Which scope owes the end of a value or of what a slot holds.
  std::unordered_map<lir::ValueId, std::size_t> owed_end_;
  std::optional<lir::BlockId> unwind_resume_block_;
  std::optional<lir::BlockId> abandon_block_;
  std::optional<lir::BlockId> return_block_;
  // Which of the body's variables each local is, where its declared type gives
  // it one, and what each local has resolved to so far.
  std::vector<std::optional<std::uint32_t>> variable_slot_;
  std::vector<std::optional<LocalBinding>> locals_;
  // The storage this body's variables live in, reserved at entry for the
  // whole body. Absent where the body declares nothing that needs one.
  std::optional<lir::Operand> variables_;
};

}  // namespace lyra::lowering::mir_to_lir
