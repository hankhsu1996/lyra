#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <variant>
#include <vector>

#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/runtime_entry.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/runtime/object_layout.hpp"
#include "lyra/support/declared_member_storage.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_domain.hpp"

namespace lyra::backend::llvm_backend {

// A library entry a node of LIR is carried out by: the symbol it is published
// under, and what crosses to it.
struct EntryCall {
  std::string symbol;
  FnAbi abi;
};

// The library entry a call or an access enters: the symbol it is published
// under, and the realization that symbol names, none where the library
// realizes the entry once whatever it is applied to.
struct LibraryEntry {
  std::string symbol;
  std::optional<Realization> realization;
};

// A value cell whose value lies where the library states, so it is read and
// written there with no entry.
struct CellStore {
  support::ValueDomain domain;
  runtime::HeldContents contents;
};

// Where the element at a position of a dynamic array's new storage lies: the
// storage's address and that many elements of the element type's size after
// it, as the core lays them.
struct GenerationElementAddress {};
// Where a position naming no element reads or writes, asked of the library for
// the element type the call is at, as the element step of a fixed-size array
// asks it.
struct NoElementAnswer {
  EntryCall entry;
};
// Where the record the library keeps of `type` lies, which this target emits
// itself rather than asking the library.
struct TypeRecordAddress {
  lir::TypeId type;
};
// How many bytes a value of `type` takes, and the alignment its address keeps,
// which this target answers from the layout it gives the type, as clang folds
// `sizeof` and `alignof` to constants.
struct TypeSize {
  lir::TypeId type;
};
struct TypeAlignment {
  lir::TypeId type;
};

// How an operator is carried out on operands of a type: by the machine, on
// addresses or machine integers; an address moved by a count of the values it
// points at, as C's pointer arithmetic moves one, which reads what it moves
// by and which way off the operation itself, as clang's
// `emitPointerArithmetic` reads them off the expression; on identities of
// references owning nothing; on the floats a real is; on the words of an
// integral value; or by the entry the library realizes for the type's domain.
struct MachineOperator {
  lir::Signedness signedness;
};
struct AddressOffset {};
struct IdentityOperator {};
struct RealOperator {};
struct IntegralOperator {};
using OperatorForm = std::variant<
    MachineOperator, AddressOffset, IdentityOperator, RealOperator,
    IntegralOperator, EntryCall>;

// Which way a place is reached for, which is what a position naming nothing
// answers and which entry a container is asked through. A step into a container
// reaches a different element for each: a read of one that is not there reads
// the default and changes nothing, and a write to one allocates or discards it
// by the container's own rule.
enum class PlaceAccess : std::uint8_t { kRead, kWrite };

// A place naming a capability wrapper's contents, which have no address of
// their own, so an access goes through the wrapper: the domain that picks its
// library entries, the declaration of the wrapper it is, and the place naming
// it.
struct WrapperPlace {
  support::ValueDomain domain{};
  support::LibraryDecl declared{};
  lir::Place wrapper;
};

// How a store is carried out: through a wrapper, which is what gives the write
// its meaning; by a value cell's entry or, where the cell states its value
// lies, there; or into a value already at the place.
struct WrapperStore {
  lir::Place wrapper;
  EntryCall entry;
};
struct CellEntryStore {
  EntryCall entry;
};
struct AddressStore {};
using StoreForm =
    std::variant<WrapperStore, CellEntryStore, CellStore, AddressStore>;

// How a write in progress with something to consult writes bits of the value it
// designates. Either entry keeps what the bits held and tells the variable
// which of them moved (LRM 4.3): one stores the value with the bits written
// into it, which the body works out as it does where nothing is consulted, and
// the other writes them into a value too wide to be copied for them.
struct StoreOfValue {
  EntryCall entry;
};
struct InsertionOfBits {
  EntryCall entry;
};
using DesignatedBitsStore = std::variant<StoreOfValue, InsertionOfBits>;

// How a step into one element is taken: arithmetic within a fixed-size
// unpacked array, of the count its type states, with what a position naming no
// element is answered by (LRM 7.4.5), or the entry its container is asked
// through and how each coordinate crosses. A run-time-sized array's element is
// where its own body says.
struct StepWithinArray {
  EntryCall no_element;
};
struct StepByEntry {
  StepEntry entry;
  std::vector<PassMode> coordinates;
};
using ElementStep = std::variant<StepWithinArray, StepByEntry>;

// Where a write in progress of part of a variable (LRM 11.5.1) goes on to: an
// element of a fixed-size array, a component of the value designated, or a
// member of a tagged union, which lies where the union does.
struct WriteOfElement {
  lir::TypeId array;
  StepWithinArray step;
};
struct WriteOfComponent {
  lir::TypeId aggregate;
  std::size_t index;
};
struct WriteOfTaggedMember {};

// The steps of such a write this target makes itself where the write has
// nothing to consult, as a C++ compiler makes them of the library's inline
// ones, the library's own step being made otherwise: opening it on a variable
// whose value of `domain` lies where the library states, going on to a part,
// and landing on the part reached. Designating the whole of what a write was
// opened on is the same whatever the write consults.
struct WriteOpened {
  support::ValueDomain domain;
};
struct WriteOfWhole {};
struct WriteOfPart {
  std::variant<WriteOfElement, WriteOfComponent, WriteOfTaggedMember> part;
};
struct WriteLanded {};

// How a call of the layer above is carried out, the role of clang's `CGCallee`:
// on the entry or the body it names; as the operand it was handed, where a
// unique pointer is the address of the storage it takes over, as a Rust `Box`
// is; where a dynamic array's new storage places an element; where a position
// naming no element reaches; where a type's record lies; how large or how
// aligned a type is; or as a step of a write in progress.
struct OrdinaryCall {};
struct ForwardedOperand {};
using CallForm = std::variant<
    OrdinaryCall, ForwardedOperand, GenerationElementAddress, NoElementAnswer,
    TypeRecordAddress, TypeSize, TypeAlignment, WriteOpened, WriteOfWhole,
    WriteOfPart, WriteLanded>;

// How each node of one function is carried out on this target, the role of
// LLVM's `TargetLowering`, which says whether an operation is an instruction or
// a library call. The query for what a unit needs and emission both ask it,
// which is what keeps them one decision. An answer here reads the types of a
// function's operands, so it is made per function, and reads LIR alone.
class TargetLowering {
 public:
  TargetLowering(const lir::CompilationUnit& unit, const lir::Function& fn);

  // How `call`, answering a value of `result_type`, is carried out.
  [[nodiscard]] auto CallFormOf(
      const lir::CallInstr& call, lir::TypeId result_type) const -> CallForm;
  // What crosses `call`, an ordinary call answering a value of `result_type`. A
  // library entry's arguments cross as its declaration reads them; every other
  // callee is code whose parameters are already typed, so what the call states
  // is what crosses, and a cell's being built is what crosses to the entry
  // building it.
  [[nodiscard]] auto FnAbiOf(
      const lir::CallInstr& call, lir::TypeId result_type) const
      -> diag::Result<FnAbi>;
  // The entry a call on a builtin enters.
  [[nodiscard]] auto EntryOf(
      const lir::BuiltinTarget& target, const lir::CallInstr& call,
      lir::TypeId result_type) const -> diag::Result<LibraryEntry>;
  // The entry that brings a value of type `result` into existence, given the
  // operands the construction states. A type comes into existence one way, so
  // naming it names the entry.
  [[nodiscard]] auto ConstructorOf(
      const lir::CallInstr& call, lir::TypeId result) const
      -> diag::Result<std::string>;
  // How `binary` is carried out.
  [[nodiscard]] auto OperatorFormOf(const lir::BinaryInstr& binary) const
      -> diag::Result<OperatorForm>;
  // How `store` is carried out.
  [[nodiscard]] auto StoreFormOf(const lir::StoreInstr& store) const
      -> diag::Result<StoreForm>;
  // The entries reading and writing bits of type `bits` within a value of type
  // `whole` lying in storage, the last part starting at a value of `start`,
  // where the machine does not.
  [[nodiscard]] auto BitsLoadCallOf(
      lir::TypeId whole, lir::TypeId start, lir::TypeId bits) const
      -> EntryCall;
  [[nodiscard]] auto BitsStoreCallOf(
      lir::TypeId whole, lir::TypeId start, lir::TypeId bits) const
      -> EntryCall;
  // How bits of type `bits` are written within the value of type `value` a
  // write in progress designates, reached through `designation`, the last part
  // starting at a value of `start`.
  [[nodiscard]] auto DesignatedBitsStoreOf(
      lir::TypeId designation, lir::TypeId value, lir::TypeId start,
      lir::TypeId bits) const -> diag::Result<DesignatedBitsStore>;
  // How a step at `coordinates` into the value of `container` is taken for
  // `access`.
  [[nodiscard]] auto ElementStepOf(
      lir::TypeId container, std::span<const lir::Operand> coordinates,
      PlaceAccess access) const -> diag::Result<ElementStep>;
  // The storage begun or ended at `place`, of the type the place has, as the
  // declaration it lies in gives a member of it: none for the parts of an
  // object, which its class begins and ends in a function of their own.
  [[nodiscard]] auto StorageAt(const lir::Place& place) const
      -> diag::Result<std::optional<support::DeclaredMemberStorage>>;
  // The capability wrapper `place` names the contents of, where it does. It is
  // the one site that asks that of a place, so however deep the chain is an
  // access through a wrapper is classified once.
  [[nodiscard]] auto WrapperPlaceOf(const lir::Place& place) const
      -> diag::Result<std::optional<WrapperPlace>>;
  // The domain of the value cell `place` names, where the storage it reaches is
  // one, read and written through itself rather than off its address.
  [[nodiscard]] auto PlaceValueCellDomain(
      const lir::Place& place, lir::TypeId value) const
      -> std::optional<support::ValueDomain>;
  // Whether `call`, answering a value of `result_type`, builds its answer in
  // storage the caller gives, where the call makes a value its caller owns.
  [[nodiscard]] auto AnswersInStorage(
      const lir::CallInstr& call, lir::TypeId result_type) const -> bool;

 private:
  // The step of a write in progress `call`, on `builtin`, is made as; none
  // where the library makes it whatever the write consults.
  [[nodiscard]] auto WriteStepOf(
      const lir::BuiltinTarget& builtin, const lir::CallInstr& call) const
      -> std::optional<CallForm>;

  // How each of `coordinates` crosses to `entry`, which reads the one after
  // its receiver first.
  [[nodiscard]] auto CoordinatesCrossing(
      support::BuiltinFn entry, std::span<const lir::Operand> coordinates) const
      -> std::vector<PassMode>;

  // The construction of a value of type `result`: its entry, how that entry
  // reads the operands the construction states, the realization it enters,
  // none where the library realizes it once, and what the entry is told of
  // the type it answers at.
  struct Construction {
    std::string symbol;
    support::OperandReadings operands;
    std::optional<Realization> realization;
    support::AnswerTold answer_told;
  };
  [[nodiscard]] auto ConstructionOf(
      const lir::CallInstr& call, lir::TypeId result) const
      -> diag::Result<Construction>;
  // The same for a type the library declares, whose declaration names what
  // builds one in `declaring`, each entry reached as the shared entry
  // declaration names it.
  [[nodiscard]] auto ConstructorEntryOf(
      const support::LibraryConstructor& declaring, const lir::CallInstr& call,
      lir::TypeId result) const -> diag::Result<Construction>;

  // A call's operands as the values of their types they are.
  [[nodiscard]] auto StatedOperands(const lir::CallInstr& call) const
      -> std::vector<StatedOperand>;

  [[nodiscard]] auto OperandType(const lir::Operand& operand) const
      -> lir::TypeId;
  // The storage an operand reaches: this target holds storage as its address,
  // and holds as a handle only what names storage someone else owns -- a
  // driver, which names a contribution the net owns, and a reference, which
  // names the storage a caller lent -- so an operand is either that address or
  // the handle itself, and either way reaches exactly one.
  [[nodiscard]] auto StorageReached(lir::TypeId operand) const
      -> const lir::Type&;
  // The type of the values held by the storage an operand reaches, for an
  // operation whose own name already says which storage it acts on.
  [[nodiscard]] auto ValuesBehind(lir::TypeId operand) const -> lir::TypeId;

  const lir::CompilationUnit* unit_;
  const lir::Function* fn_;
};

}  // namespace lyra::backend::llvm_backend
