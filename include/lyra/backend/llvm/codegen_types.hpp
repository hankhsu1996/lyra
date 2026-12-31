#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <unordered_map>
#include <variant>
#include <vector>

#include <llvm/IR/Attributes.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Type.h>
#include <llvm/Support/Alignment.h>

#include "lyra/backend/llvm/machine_signature.hpp"
#include "lyra/backend/llvm/operand_value.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/layout.hpp"

namespace llvm {
class IRBuilderBase;
class Value;
}  // namespace llvm

namespace lyra::lir {
struct CompilationUnit;
}  // namespace lyra::lir

namespace lyra::backend::llvm_backend {

class CodeGenModule;
struct LlvmFnAbi;

// Where each component of a product -- a tuple, or a structure a declaration
// names -- sits in the storage the value occupies. A product is laid out the
// way a C record is: each component at the first offset its own alignment
// allows after the one before, and the whole rounded to the widest alignment
// among them, so a component's position follows from the components ahead of it
// and nothing else.
struct ProductLayout {
  std::vector<lir::TypeId> components;
  std::vector<std::size_t> offsets;
  support::ObjectLayout storage;
};

// How an array is laid out: its elements one after another `stride` bytes
// apart, where the array lies. `storage` is what the array takes of whatever
// holds it.
struct ArrayLayout {
  lir::TypeId element;
  std::uint64_t count = 0;
  std::uint64_t stride = 0;
  support::ObjectLayout storage{};
};

// How a tagged union is laid out: its members overlaid at its start, as large
// as the largest and aligned as the strictest, and the tag after them at its
// own alignment (LRM 7.3.2). `storage` is what the union takes of whatever
// holds it.
struct TaggedUnionFields {
  std::vector<lir::TypeId> members;
  value::TagPlacement tag;
  support::ObjectLayout storage{};
};

// How a value laid out by its type places its parts, as rustc's layout states
// a type's `FieldsShape`: a product's components side by side, an array's
// elements in a row, or a tagged union's members overlaid at its start.
using FieldsShape = std::variant<
    const ProductLayout*, const ArrayLayout*, const TaggedUnionFields*>;

// The storage a holder gives an object of the library's: the storage stated
// for it, which every class a backend builds there fits, so a frame holds what
// MIR counted it to.
auto HolderStorageOf(const support::RuntimeObject& object)
    -> support::ObjectLayout;

// What a LIR type is in LLVM's types: the one a value of it is computed with,
// and how much storage a value of it takes.
class CodeGenTypes {
 public:
  // Made for one module and reading its context and unit from it, as clang's
  // `CodeGenTypes` is made from its `CodeGenModule`: how large a closure is
  // follows from how its captures are placed, which the module computes for
  // every declaration, placing every closure's before any body asks.
  explicit CodeGenTypes(CodeGenModule& module);

  // The type standing for what a value of `id` is computed with, and the one a
  // function of the program answers one at, as rustc's `immediate_llvm_type`
  // answers one: a register's; a structure of the two registers of a value held
  // in a pair of them, an integral value whose bits may be x or z or a view;
  // and an address for one an operand names by where it lies. A value of any
  // but the last lies in storage as the bytes of this type, an integral plane
  // being as wide here as it is there, so reading one takes no instruction
  // beside the loads.
  auto Map(lir::TypeId id) -> llvm::Type*;
  // The type a value of `type` crosses to and from the library at: an address,
  // where the value lies, for one held in storage, and the one it is computed
  // with otherwise.
  auto MapForLibrary(lir::TypeId type) -> llvm::Type*;

  // The value of `type` lying at `at`, and one put there, for a type whose
  // operands are not named by where they lie.
  auto Load(llvm::IRBuilderBase& builder, lir::TypeId type, llvm::Value* at)
      -> OperandValue;
  void Store(
      llvm::IRBuilderBase& builder, lir::TypeId type, const OperandValue& value,
      llvm::Value* at);

  // The machine type a callee a call crosses to as `abi` arranges is declared
  // at, as clang's `CodeGenTypes::GetFunctionType` answers one from a
  // `CGFunctionInfo`: each thing the arrangement hands over, in the order it
  // is handed, and what comes back.
  auto GetFunctionType(const LlvmFnAbi& abi) -> llvm::FunctionType*;
  // The attributes that callee is declared with, and that each call of it has:
  // LLVM reads them off the call where it goes through a pointer. They are one
  // for one with the parameters of the type above, as clang's
  // `ConstructAttributeList` answers them from a `CGFunctionInfo`.
  auto AttributesOf(const LlvmFnAbi& abi) -> llvm::AttributeList;
  // How a value of `type` narrower than an `int` is extended as it crosses a
  // call: by its sign where the type is a signed machine integer.
  [[nodiscard]] auto ExtensionOf(lir::TypeId type) const -> ArgExtension;

  // The storage a value an owner holds occupies. A product's -- a tuple, or
  // a structure -- is composed from its components'; an array's is its
  // elements'; a tagged union's is its members' overlaid, then its tag; a
  // scalar's is its own bytes, as the machine holds one of its kind; a machine
  // integer's is that integer's; every other owned value is one runtime
  // object, whose storage the library states.
  auto LayoutOf(lir::TypeId type) -> support::ObjectLayout;
  // How a coroutine's promise is laid out: the library's own promise first,
  // where the library's coroutine handle finds it, then the value of `answer`
  // the body completes with where it has one, which its awaiter moves out from
  // there.
  auto PromiseLayoutOf(std::optional<lir::TypeId> answer)
      -> value::ProductLayout;
  // An integral type as the value layer states one, or nothing for a type that
  // is not integral.
  [[nodiscard]] auto IntegralShapeOf(lir::TypeId type) const
      -> std::optional<value::IntegralShape>;
  // The same of a type that has to be integral -- one held as its bits, or one
  // a library entry is told the width, the signedness or the states of: any
  // other type there is a compiler defect.
  [[nodiscard]] auto RequiredIntegralShapeOf(lir::TypeId type) const
      -> value::IntegralShape;
  // Where each component of a product sits. Asked only of a product.
  auto LayoutOfProduct(lir::TypeId product) -> const ProductLayout&;
  // Where the elements of an array lie. Asked only of one.
  auto LayoutOfArray(lir::TypeId array) -> const ArrayLayout&;
  // Where a tagged union's members and tag lie. Asked only of a tagged union.
  auto LayoutOfTaggedUnion(lir::TypeId tagged_union)
      -> const TaggedUnionFields&;
  // Where each member of a structure of the library lies. Asked only of one.
  auto LayoutOfLibraryProduct(lir::TypeId product) -> const ProductLayout&;
  // How a value laid out by its type places its parts. Asked only of one.
  auto FieldsOf(lir::TypeId laid_out) -> FieldsShape;
  // Where a tagged union keeps its tag. Asked only of a tagged union.
  auto TagOf(lir::TypeId tagged) -> value::TagPlacement;

  auto Ptr() const -> llvm::PointerType* {
    return ptr_ty_;
  }
  // A contiguous array of values named by its first-element pointer and length,
  // which a call hands over as those two, one argument each.
  auto Span() const -> llvm::StructType* {
    return span_ty_;
  }
  // One run of bits of an integral value, in which the bits a write is handed
  // lie, as it crosses the runtime boundary: where it starts, and how many bits
  // it has.
  auto BitRunType() const -> llvm::StructType* {
    return bit_run_ty_;
  }
  auto Void() const -> llvm::Type*;

 private:
  // Each parameter a callee a call crosses to as `abi` arranges has, in order,
  // which its type and its attributes are both read off.
  [[nodiscard]] auto ParamsOf(const LlvmFnAbi& abi) const
      -> std::vector<MachineParam>;
  // The register a real or a machine float of `width` is computed in.
  [[nodiscard]] auto FloatOf(support::FloatWidth width) const -> llvm::Type*;
  // How a value of `type` that is no address of itself is aligned where it
  // lies: as the design lays it out, or as the target does machine data.
  auto AlignmentOf(lir::TypeId type) -> llvm::Align;
  // The storage machine data the design does not hold takes where it lies: a
  // machine number or boolean, an address, or a structure of such data laid
  // out as C does.
  auto MachineDataLayout(lir::TypeId type) -> support::ObjectLayout;
  // The storage `members` overlay, each laid out by its own type.
  auto OverlayOf(std::span<const lir::TypeId> members) -> support::Layout;

  llvm::LLVMContext* ctx_;
  const lir::CompilationUnit* unit_;
  llvm::PointerType* ptr_ty_;
  llvm::StructType* span_ty_;
  llvm::StructType* bit_run_ty_;
  CodeGenModule* module_;
  std::unordered_map<lir::TypeId, llvm::Type*> cache_;
  std::unordered_map<lir::TypeId, ProductLayout> products_;
  std::unordered_map<lir::TypeId, ArrayLayout> arrays_;
  std::unordered_map<lir::TypeId, TaggedUnionFields> tagged_unions_;
};

}  // namespace lyra::backend::llvm_backend
