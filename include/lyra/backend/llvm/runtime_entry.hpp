#pragma once

#include <cstdint>
#include <string>
#include <string_view>

#include "lyra/lir/function.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/declared_member_storage.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::backend::llvm_backend {

// What every runtime-library entry's symbol opens with. It is what tells an
// undefined name in a generated module apart from the ones resolved some other
// way -- another unit's generated symbol, a foreign function, the host's
// allocator -- so a reader of a module can say which absences the library is
// answerable for.
inline constexpr std::string_view kRuntimeSymbolPrefix = "lyra_rt_";

// A library entry a step into a value is taken by, and the symbol its
// realization for that value is published under.
struct StepEntry {
  support::BuiltinFn entry;
  std::string symbol;
};

// The entries a step to one element of a value is taken by: the one answering
// with the element as it is, and the one answering with the storage a write
// lands in. An associative array is reached by a key, which is an entry of its
// own serving every one, and every other container by a position, realized per
// value domain it is held in (LRM 7.8, 7.4.5).
struct ElementEntries {
  StepEntry read;
  StepEntry write;
};
auto KeyedElementEntries() -> ElementEntries;
auto PositionedElementEntries(support::ValueDomain domain) -> ElementEntries;

// How this target realizes an instruction or a construction the layer above it
// states, where that realization is a library call. Nothing outside this target
// names one: what is to be done is stated a layer up and how it happens is this
// target's alone, so another realizing the same instruction differently shares
// none of these. An operation any layer above can state is named in the entry
// set both targets read instead, and reaches a symbol through that name.
enum class RuntimeOp : std::uint8_t {
  // A reference built over an address: over a subscribable variable's cell,
  // named by the domain the cell holds since where its value lies inside it is
  // the cell's type's to say; over a net, the member it shows its value
  // through, named by the domain the net holds since where that member lies in
  // it is the net's type's to say; or over storage nothing is told about, which
  // is the value's own address and so names nothing.
  kCellRefer,
  kResolvedNetRefer,
  kUnresolvedNetRefer,
  kReferStorage,
  kRunProgram,
  kClosureBoxEnd,
  kObjectAdopt,
  kSharedCellMake,
  kSharedPointerDeref,
  // The table of the bodies an object's class answers one interface it
  // implements with, found among those its definition lists.
  kInterfaceTable,
  // The part of an object the runtime library defines, built and ended where
  // the object lies, before and after every member of its own.
  kBeginLibraryPart,
  kEndLibraryPart,
  kToBool,
  // A fixed-size unpacked array built of copies of a unit of elements, laid
  // down as many times over as fill the array, as rustc's `Rvalue::Repeat`
  // builds one: how many elements there are is the type's to say.
  kRepeat,
  kSettleDeparture,
  // What a coroutine body asks of the promise its frame holds, under the names
  // a C++ coroutine's promise answers them by: that the body returned, and,
  // awaited by the body's last suspension, the frame control goes on in.
  kReturnVoid,
  kFinalSuspend,
  // What stands between a type's own operations and the type the library asks
  // them through: the stream a type's function answers written into the stream
  // the type was handed, and a value built by its type's function out of such
  // a stream; and the same two for a type whose stream is a run of bits as long
  // as the value makes it.
  kStreamWrite,
  kStreamBuild,
  kRunWrite,
  kRunBuild,
  // The positions a type's function answers of a value a net resolves,
  // written into the view the net hands it.
  kPositionsWrite,
  // Bits read out of an integral value where they lie (LRM 11.5.1), and bits
  // written into the words of one held at a place.
  kExtractBits,
  kInsertBits,
  // Bits written into the integral value wider than a word a write in progress
  // designates, which hears which of them moved, named by the domain that value
  // is held in: it costs the words the bits lie in and not the value.
  kInsertDesignatedBits,
  // What a position of a fixed-size unpacked array naming no element reaches
  // (LRM 7.4.5), which the element type answers since no array is asked: the
  // default a read yields, and storage no read reaches for a write to land in.
  kElementDefault,
  kDiscardedWrite,
  // A value cell's value read and written where the library keeps it, for a
  // cell that keeps an object of the library's own: a read answers the value
  // where it lies, and a write lands at the representation the cell's
  // declaration gave it.
  kValueCellLoad,
  kValueCellStore,
  // Ending an object held in the generated body's own storage, copying one into
  // further storage, moving one into storage that takes it over -- a slot, or
  // what a caller gave for a body's answer -- and writing one into an object
  // already there, which goes on being that object. Each is named by the object
  // it acts on. Building one member's storage empty where its owner was laid
  // out is named by that storage, and so is ending it.
  kConstruct,
  kDestroy,
  kCopy,
  kRelocate,
  kAssign,
};

// The operation's stable spelling, which is the operation half of the symbol
// of every entry realizing it.
auto RuntimeOpName(RuntimeOp op) -> std::string_view;

// The operation of the library's that carries out `step` on a value it
// realizes.
auto RuntimeOpOf(support::ValueStep step) -> RuntimeOp;

// The symbol of the type of a value held in `domain`, which the library
// defines once per kind of value it holds as an object of its own and
// generated code hands over beside such a value. It names data, where every
// other symbol here names an entry.
auto ValueTypeSymbol(support::ValueDomain domain) -> std::string;

// The symbol of the whole of what the library states of the language's
// operations on a value held in `domain`, a kind no other type parameterizes.
auto ValueOperationsSymbol(support::ValueDomain domain) -> std::string;

// Witnesses the library defines once for every type of a kind, which generated
// code names where it states such a type, and the entry a table names for an
// operation the language does not define for its type.
inline constexpr std::string_view kIntegralValueWitnessTableSymbol =
    "lyra_rt_integral_value_witness_table";
inline constexpr std::string_view kIntegralOperationFunctionsSymbol =
    "lyra_rt_integral_operation_functions";
inline constexpr std::string_view kFixedArrayStepWitnessTableSymbol =
    "lyra_rt_fixed_array_step_witness_table";
inline constexpr std::string_view kTupleStepWitnessTableSymbol =
    "lyra_rt_tuple_step_witness_table";
inline constexpr std::string_view kDynamicArrayStepWitnessTableSymbol =
    "lyra_rt_dynamic_array_step_witness_table";
inline constexpr std::string_view kQueueStepWitnessTableSymbol =
    "lyra_rt_queue_step_witness_table";
inline constexpr std::string_view kFixedArrayAssignmentWitnessTableSymbol =
    "lyra_rt_fixed_array_assignment_witness_table";
inline constexpr std::string_view kDynamicArrayAssignmentWitnessTableSymbol =
    "lyra_rt_dynamic_array_assignment_witness_table";
inline constexpr std::string_view kQueueAssignmentWitnessTableSymbol =
    "lyra_rt_queue_assignment_witness_table";
inline constexpr std::string_view
    kAssociativeArrayAssignmentWitnessTableSymbol =
        "lyra_rt_associative_array_assignment_witness_table";
// The bounds of an array no declaration limits (LRM 7.10.5).
inline constexpr std::string_view kUnboundedSymbol = "lyra_rt_unbounded";
inline constexpr std::string_view kTypeLacksOperationSymbol =
    "lyra_rt_type_lacks_operation";

// The symbol a runtime entry is published under. An operation realized per
// value representation leads with that representation, so one library serves
// every representation, and naming one for a representation the library does
// not realize it for is refused.
//
// Every overload takes the operation as itself rather than as text, so a symbol
// cannot be spelled from a string: an operation is nameable here only if some
// closed set already publishes its spelling.
auto RuntimeSymbol(RuntimeOp op) -> std::string;
auto RuntimeSymbol(support::ValueDomain domain, RuntimeOp op) -> std::string;
auto RuntimeSymbol(support::RuntimeObject object, RuntimeOp op) -> std::string;
// A member's storage leads with the domain it holds values of, where its kind
// holds any, and then the kind.
auto RuntimeSymbol(support::DeclaredMemberStorage storage, RuntimeOp op)
    -> std::string;
auto RuntimeSymbol(support::ValueDomain domain, lir::BinaryOp op)
    -> std::string;
auto RuntimeSymbol(lir::ControlEffectTarget::Op op) -> std::string;
auto RuntimeSymbol(lir::CoroutineTarget::Op op) -> std::string;
auto RuntimeSymbol(support::ValueDomain domain, lir::OpenWriteTarget::Op op)
    -> std::string;
auto RuntimeSymbol(support::BuiltinFn fn) -> std::string;
auto RuntimeSymbol(support::ValueDomain domain, support::BuiltinFn fn)
    -> std::string;

// An access through a capability wrapper leads with the wrapper's declaration
// as well, since a cell, a net, a driver and a reference each answer a read of
// one domain differently; the declaration names the family of entries it
// defines its accesses in. An access the wrapper does not define is refused
// rather than spelled, because it is an upstream mistake and not a gap. One
// giving the wrapper what another holds ends with that other's declaration.
auto RuntimeSymbol(
    support::ValueDomain domain, support::LibraryDecl wrapper,
    support::BuiltinFn fn) -> std::string;
auto RuntimeSymbol(
    support::ValueDomain domain, support::LibraryDecl wrapper,
    support::BuiltinFn fn, support::LibraryDecl source) -> std::string;
// An access one realization of which serves every value a kind of wrapper holds
// carries the wrapper's declaration alone.
auto RuntimeSymbol(support::LibraryDecl wrapper, support::BuiltinFn fn)
    -> std::string;
auto RuntimeSymbol(
    support::ValueDomain destination, support::BuiltinFn fn,
    support::ValueDomain source) -> std::string;

// How an entry this target names by an operation of its own reads each operand
// it is handed, the object or the storage it acts on first. One that states
// none takes every operand as the thing it is.
auto OperandReadingsOf(RuntimeOp op) -> support::OperandReadings;
// What such an entry is told of the type it answers at.
auto AnswerToldOf(RuntimeOp op) -> support::AnswerTold;
auto OperandReadingsOf(lir::OpenWriteTarget::Op op) -> support::OperandReadings;

}  // namespace lyra::backend::llvm_backend
