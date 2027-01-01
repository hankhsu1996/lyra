#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

#include <llvm/IR/GlobalValue.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/Passes/OptimizationLevel.h>
#include <llvm/Support/Alignment.h>

#include "lyra/backend/llvm/codegen_types.hpp"
#include "lyra/backend/llvm/codegen_value_type.hpp"
#include "lyra/backend/llvm/emit.hpp"
#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/llvm_fn_abi.hpp"
#include "lyra/backend/llvm/operand_value.hpp"
#include "lyra/backend/llvm/type_realization.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/lir/class_id.hpp"
#include "lyra/lir/closure_id.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/member_ref.hpp"
#include "lyra/lir/referent.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/support/declared_member_storage.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/sanitizer.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/support/value_step.hpp"
#include "lyra/value/integral.hpp"

namespace llvm {
class Constant;
class Function;
class FunctionCallee;
class FunctionType;
class GlobalVariable;
class IRBuilderBase;
class Value;
}  // namespace llvm

namespace lyra::lir {
struct Class;
struct CompilationUnit;
struct ConstantRecord;
struct DispatchedBehavior;
struct GlobalConstant;
struct Member;
struct StatedDispatchRef;
struct StaticStorage;
}  // namespace lyra::lir

namespace lyra::backend::llvm_backend {

class CodeGenDebugInfo;

// How a symbol linked as `linkage` says is linked here.
auto LinkageOf(support::Linkage linkage) -> llvm::GlobalValue::LinkageTypes;

// Where the storage of one declaration's own members sits in a value of it,
// laid out after whatever the declaration extends: each member's offset from
// the value's start, where the last of them ends -- which is where a
// declaration extending this one places its first -- and what the whole value
// occupies. A value of a class holds its class's definition at its start, where
// the library's root class, which every class extends, places it.
struct PlacedMembers {
  std::vector<std::uint64_t> offsets;
  std::uint64_t end = 0;
  support::Layout layout{.size = 0, .align = 1};
};

// The allocation function storage the program asks for comes from (C++ ABI
// mangling of `operator new(std::size_t)`).
inline constexpr std::string_view kOperatorNew = "_Znwm";

// Module-level code generation: owns the context and module, declares every
// callable's signature, drives per-function body generation, and yields the
// verified module. The narrow accessors hand the per-function generation the
// shared internals it needs without exposing the whole module emitter.
class CodeGenModule {
 public:
  CodeGenModule(
      const lir::CompilationUnit& unit,
      const std::optional<source::LineTables>& lines,
      llvm::OptimizationLevel level, support::Sanitizer sanitizer);
  CodeGenModule(const CodeGenModule&) = delete;
  CodeGenModule(CodeGenModule&&) = delete;
  auto operator=(const CodeGenModule&) -> CodeGenModule& = delete;
  auto operator=(CodeGenModule&&) -> CodeGenModule& = delete;
  ~CodeGenModule();

  // The verified module; or nothing, what it could not generate having been
  // reported into `sink`: every closure layout and storage it cannot lay
  // out, and otherwise every function it cannot generate.
  auto Run(diag::DiagnosticSink& sink) -> std::optional<EmittedModule>;

  auto Context() -> llvm::LLVMContext& {
    return *context_;
  }
  auto Module() -> llvm::Module& {
    return *module_;
  }
  auto Types() -> CodeGenTypes& {
    return types_;
  }
  // Where the record the library keeps of `type` lies.
  auto ValueTypeRecord(lir::TypeId type) -> diag::Result<llvm::Constant*> {
    return value_types_.GetAddrOfValueType(type);
  }
  auto Unit() const -> const lir::CompilationUnit& {
    return *unit_;
  }
  // Whether a function states where its frame storage is in use. Only what
  // reads that is worth stating it for, as clang decides
  // (`shouldEmitLifetimeMarkers`): an optimizer, which lets storage never in
  // use together share its bytes, and the address sanitizer, which reports a
  // use of storage that has gone out of use.
  auto ShouldEmitLifetimeMarkers() const -> bool {
    return should_emit_lifetime_markers_;
  }
  // What the module states for a debugger; nothing where it states no lines,
  // as clang's `CodeGenModule::getModuleDebugInfo` answers.
  auto ModuleDebugInfo() -> CodeGenDebugInfo* {
    return debug_info_.get();
  }

  // The LLVM function a unit function is emitted as, reached by the identity a
  // call carries and declared where it is first asked for. Identity is the
  // function's own, never a reconstructed symbol name.
  auto UnitFunction(lir::FunctionId function) -> llvm::Function*;
  // The function the library enters `function` by, which takes every value
  // where it lies and builds its answer in storage it is handed last: a table
  // the library reads states one signature for every type of value, so nothing
  // in it follows how wide one is. It is `function` itself where no immediate
  // crosses, and a body of this module's alone around it otherwise.
  auto UnitFunctionByAddress(lir::FunctionId function) -> llvm::Function*;

  // Data the library defines and generated code names by address, linked
  // under `symbol`.
  auto LibraryData(std::string_view symbol) -> llvm::Constant*;

  // The definition the library reads of a type whose values it builds -- a
  // class, a struct, or a closure: a constant the unit declaring the type
  // emits, which every unit reaches by the symbol it is linked under. A use
  // forwards its address without inspecting it, and a declaration of this unit
  // and one of another are named the same way.
  auto DefinitionOf(lir::TypeId type) -> llvm::Constant*;

  // A function something outside this module defines -- an entry the runtime
  // publishes, a body of another artifact, a function of the host -- declared
  // under `name` at `type`, as clang's `CodeGenModule::CreateRuntimeFunction`
  // declares one. Its narrow integers are unsigned.
  auto CreateRuntimeFunction(llvm::FunctionType* type, std::string_view name)
      -> llvm::FunctionCallee;
  // The library entry `symbol`, declared at the type a call crossing to it as
  // `abi` arranges has.
  auto RuntimeFunction(std::string_view symbol, const LlvmFnAbi& abi)
      -> llvm::FunctionCallee;
  // What a callee a call crosses to as `abi` arranges is handed ahead of the
  // storage its answer is built in, given the operands the call states. Each
  // thing an entry is told of a type is a constant, and an operand held in two
  // registers crosses as the two.
  auto BuildCallArgs(
      const LlvmFnAbi& abi, std::span<const OperandValue> operands)
      -> diag::Result<std::vector<llvm::Value*>>;
  // What a callee is told of a type, as the arguments it crosses as, appended
  // to `args`.
  auto AppendTypeArg(const TypeArg& told, std::vector<llvm::Value*>& args)
      -> diag::Result<void>;
  // The arguments the operand `value` crosses as, appended to `args`.
  auto BuildCallArg(
      const PassMode& mode, const OperandValue& value,
      std::vector<llvm::Value*>& args) -> diag::Result<void>;
  // One step of the life of a value of `type`, emitted where `builder`
  // stands, as the unit says it is carried out: a copy or a move takes where
  // the value lies and the storage it is built in, an assignment the storage
  // written into and where the value lies, an end where the value lies. A step
  // the library carries out fails where a type it has to be handed is one it
  // does not realize.
  auto EmitStep(
      llvm::IRBuilderBase& builder, lir::TypeId type, support::ValueStep step,
      std::span<llvm::Value* const> args) -> diag::Result<void>;
  // Defines the constant `value` under `symbol`, linked as `linkage` says and
  // kept at `align`, which every reference made to a declaration of that
  // symbol before then names instead.
  auto DefineConstant(
      const std::string& symbol, llvm::Constant* value,
      llvm::GlobalValue::LinkageTypes linkage, llvm::Align align)
      -> llvm::GlobalVariable*;
  // The host's allocation function, handed a size and answering with storage
  // of it, and its sized deallocation function, handed the storage and its
  // size (C++ ABI mangling of `operator delete(void*, std::size_t)`).
  auto OperatorNew() -> llvm::FunctionCallee;
  auto SizedOperatorDelete() -> llvm::FunctionCallee;

  // The value domain a value of `type` is realized in, which names the entries
  // acting on it; a type realized in no domain is one this backend does not
  // carry.
  [[nodiscard]] auto DomainOf(lir::TypeId type) const
      -> diag::Result<support::ValueDomain>;

  // The global linked under `symbol` -- a definition, or storage the whole
  // program shares -- or a declaration of it where nothing has defined it yet,
  // which the definition replaces where this unit is the one defining it. The
  // symbol is the global itself, so its address is what a reference names.
  auto GlobalNamed(const std::string& symbol) -> llvm::GlobalVariable*;

  // `value`, a value of `type`, as the data it is laid out as.
  auto ValueData(lir::TypeId type, const lir::Constant& value)
      -> llvm::Constant*;
  // `value`, an immediate of `type`, as the registers it is computed with,
  // read out of the data it is laid out as.
  auto ImmediateConstant(lir::TypeId type, const lir::Constant& value)
      -> OperandValue;
  // One of the unit's constants: data laid out as a value of its type is, whose
  // address is where the value lies. The module defines the ones its code and
  // its definitions name.
  auto GetAddrOfConstant(lir::ConstantId constant) -> llvm::GlobalVariable*;
  // `value`, a value of `type`, as new data of this module alone whose address
  // is where the value lies, for a build to copy from: as clang's
  // `createUnnamedGlobalFrom` lays out an aggregate whose every part is
  // constant.
  auto CreateUnnamedGlobalFrom(lir::TypeId type, const lir::Constant& value)
      -> llvm::GlobalVariable*;
  // Whether every byte `constant` is laid out as is zero.
  auto IsZeroConstant(lir::ConstantId constant) -> bool;
  // The address of what `referent` names, wherever the address stands: an
  // operand, a part of a constant, a slot of a table.
  auto AddressOf(const lir::Referent& referent) -> llvm::Constant*;

  // How a value of the declaration `type` names is laid out -- a class of this
  // unit or of another, the part the runtime library builds where a class
  // extends one of its classes, or a closure, its captures after the library's
  // part. Laid out once per declaration: its own members after the whole of
  // what it extends.
  auto PlacedMembersOf(lir::TypeId type) -> diag::Result<const PlacedMembers*>;
  // How far into a value of the declaration declaring it `member` lies, which
  // a constant stating a field's offset holds.
  auto OffsetOf(const lir::StatedMemberRef& member) -> std::uint64_t;
  // How large a value of the closure type `closure` is, from its captures as
  // they are laid out; every closure's are laid out before any body is
  // generated.
  [[nodiscard]] auto ClosureLayout(lir::TypeId closure) const
      -> support::Layout;

  // The layout an allocation of a complete object of `type` asks for -- the
  // whole layout of the declaration it names, or what any other value is laid
  // out in -- whose size is what `operator new` is asked for and sized
  // `operator delete` told, and what a type's size or alignment answers.
  auto AllocationLayoutOf(lir::TypeId type) -> diag::Result<support::Layout>;

  // Builds, at `storage`, a variable's cell of the type `cell`, as a body's
  // variable is built where its declaration is reached.
  auto BuildCell(
      llvm::IRBuilderBase& builder, lir::TypeId cell, llvm::Value* storage)
      -> diag::Result<void>;

  // `storage`, holding a complete object of `pointee` no longer, given back to
  // the host's sized deallocation function, as clang's `EmitDeleteCall` does.
  auto EmitDeleteCall(
      llvm::IRBuilderBase& builder, lir::TypeId pointee, llvm::Value* storage)
      -> diag::Result<void>;

  // Members of the types `members`, each in the slot `role` asks for, laid out
  // after `after`.
  auto PlaceMembers(
      std::span<const lir::TypeId> members, MemberSlotRole role,
      const PlacedMembers& after) -> diag::Result<PlacedMembers>;

  // Which of the bodies the table of a value's class holds answers `behavior`
  // (LRM 8.20): those of the introducer's lineage come first, so it lies where
  // it does in the introducer's own table, in every class extending that one.
  auto DispatchSlotOf(const lir::StatedDispatchRef& behavior) -> std::uint64_t;

  // Begins, and ends, the parts of the value at `value` that the class `cls`
  // places -- its own and those of what it extends: by that class's own base
  // object creation and destructor, or by the library where it is one of the
  // library's classes.
  void BeginParts(
      llvm::IRBuilderBase& builder, lir::TypeId cls, llvm::Value* value);
  void EndParts(
      llvm::IRBuilderBase& builder, lir::TypeId cls, llvm::Value* value);
  // Builds, at `at`, the storage a member of `type` is held as.
  auto BuildMemberStorage(
      llvm::IRBuilderBase& builder, lir::TypeId type,
      support::DeclaredMemberStorage storage, llvm::Value* at)
      -> diag::Result<void>;
  // Begins the storage at `at`, a member of `type` held as `storage`, holding
  // nothing yet.
  auto BeginStorageAt(
      llvm::IRBuilderBase& builder, lir::TypeId type,
      support::DeclaredMemberStorage storage, llvm::Value* at)
      -> diag::Result<void>;
  // Ends what the storage at `at`, a member of `type` held as `storage`,
  // holds, and the storage with it.
  auto EndStorageAt(
      llvm::IRBuilderBase& builder, lir::TypeId type,
      support::DeclaredMemberStorage storage, llvm::Value* at)
      -> diag::Result<void>;

  // The symbol of the allocating creation of `cls`, a class some unit
  // declares.
  [[nodiscard]] auto CreationSymbol(lir::TypeId cls) const -> std::string;

 private:
  // A step the library carries out on a value of `type` it holds as `object`,
  // taking where the values the step reads and writes lie, as every step does.
  auto EmitLibraryStep(
      llvm::IRBuilderBase& builder, lir::TypeId type,
      const support::RuntimeObject& object, support::ValueStep step,
      std::span<llvm::Value* const> args) -> diag::Result<void>;
  // Ends the object at `object` through its class's definition, which ends it
  // as the class it was created as and gives its storage back.
  void EndObject(llvm::IRBuilderBase& builder, llvm::Value* object);
  // Whether a member of `type` held as `storage` is the bytes this backend lays
  // a value of the type out in -- a product's, a fixed-size unpacked array's,
  // a scalar's, a machine integer's -- rather than an object of the library.
  [[nodiscard]] auto HoldsItsBytesInline(
      lir::TypeId type, support::DeclaredMemberStorage storage) const -> bool;
  // What a member of `type` held as `storage` occupies.
  [[nodiscard]] auto MemberLayout(
      lir::TypeId type, support::DeclaredMemberStorage storage)
      -> support::ObjectLayout;
  // How a variable of `type` is held: a body's own, a cell built in storage it
  // is handed, and storage the whole program shares are all held so. Fails
  // where this target has no storage for the type.
  [[nodiscard]] auto VariableStorageOf(lir::TypeId type) const
      -> diag::Result<support::DeclaredMemberStorage>;
  // The arguments that tell an entry how wide an integral type is, and whether
  // it is four-state.
  auto WidthArg(const value::IntegralShape& shape) -> llvm::Constant*;
  auto FourStateArg(const value::IntegralShape& shape) -> llvm::Constant*;
  // What ends the storage of a member held as `storage`, handed where it is.
  auto MemberStorageDestructor(support::DeclaredMemberStorage storage)
      -> llvm::Function*;

  // The module's function linked under `name`, declared at `type` where it is
  // first asked for, as clang's `CodeGenModule::GetOrCreateLLVMFunction`
  // answers one. Every reference to a function of the unit comes through here,
  // so one of this module's alone is generated once any reaches it. A name has
  // one type, so asking for it at another is refused.
  auto GetOrCreateLLVMFunction(std::string_view name, llvm::FunctionType* type)
      -> llvm::Function*;
  auto DeclareCallable(lir::FunctionId id) -> llvm::Function*;
  // Generates the body of the function `id`.
  void EmitFunction(lir::FunctionId id, diag::DiagnosticSink& sink);
  // Generates the body of every function of this module's alone that something
  // refers to, and of each one those bodies refer to in their turn, as clang's
  // `CodeGenModule::EmitDeferred` does.
  void EmitDeferred(diag::DiagnosticSink& sink);
  // The function linked under `name`, declared as a call crossing to it as
  // `abi` arranges finds it.
  auto DeclareFunction(std::string_view name, const LlvmFnAbi& abi)
      -> llvm::Function*;
  // How a function taking `params` and answering `result` is called, as this
  // module declares a function of its own and one another module emits.
  auto ArrangeFunction(std::span<const lir::TypeId> params, lir::TypeId result)
      -> LlvmFnAbi;
  // The same of the unit's function `id`.
  auto ArrangeUnitFunction(lir::FunctionId id) -> LlvmFnAbi;
  // The function another module emits under `symbol`, declared at
  // `prototype`, the type that module published it with.
  auto ExternalFunction(const std::string& symbol, lir::TypeId prototype)
      -> llvm::Function*;
  // Emits the body building the storage this unit shares, and asks the target
  // to run it before the program starts. Composing the program is what settles
  // when that is -- a linker collects it, a session runs it on the way up --
  // and the unit states the same thing either way.
  auto EmitSharedStorageConstruction() -> diag::Result<void>;
  // Defines the storage itself under its symbol, which is what every reference
  // to it names.
  auto DefineSharedStorage(const lir::StaticStorage& storage)
      -> diag::Result<void>;
  // Builds that storage before the program starts, and hands the platform what
  // ends it after the program exits.
  auto StateSharedStorage(
      llvm::IRBuilderBase& builder, const lir::StaticStorage& storage)
      -> diag::Result<void>;
  // Defines the vtable of one closure this unit declares: what ends its
  // captures, and the body a call runs in the protocol that body answers to.
  auto EmitClosureVTable(lir::ClosureId id) -> diag::Result<void>;
  // Defines the data `constant` states, under its symbol and linkage.
  auto DefineData(const lir::GlobalConstant& constant) -> llvm::GlobalVariable*;
  // An address a constant holds, as the data it is.
  auto AddressData(const lir::Constant& address) -> llvm::Constant*;

  // A structure of the library, of type `type`, as data, each member where the
  // library's own declaration of the structure puts it.
  auto LibraryRecordData(lir::TypeId type, const lir::ConstantRecord& record)
      -> llvm::Constant*;
  // A structure the source declares, of type `type`, as data, each member where
  // this backend lays a value of the type out.
  auto ProductData(lir::TypeId type, const lir::ConstantRecord& record)
      -> llvm::Constant*;
  // An array of type `type` as data, its elements one after another at the
  // stride this backend lays a value of the type out at.
  auto ArrayData(lir::TypeId type, const lir::ConstantArray& array)
      -> llvm::Constant*;
  // A view of entries of a constant array as data.
  auto SpanData(const lir::ConstantSpan& span) -> llvm::Constant*;
  // What code generation reads of a class a value holds part of, of this unit
  // or another: the symbol its definition is linked under; what it extends,
  // which is nothing for an interface, of which no value is built, and
  // the part the library builds where it extends no declared class; its own
  // members; and the behaviors an object of it dispatches on.
  struct Declared {
    std::string definition;
    std::optional<lir::TypeId> base;
    std::span<const lir::Member> members;
    std::span<const lir::DispatchedBehavior> dispatch;
  };
  [[nodiscard]] auto DeclarationOf(lir::TypeId type) const -> Declared;
  // Emits the tables an object of the class `cls` of this unit dispatches
  // through: its own, the body of each behavior in the order the class states
  // them, and one for each interface it implements.
  void EmitTables(const lir::Class& cls, const Declared& declared);
  // The address of what `body`, a code address a class states, names.
  auto EntryAddress(const std::optional<lir::TableBody>& body)
      -> llvm::Constant*;
  // Throws where `type` is a class the unit states part of the members of,
  // whose size that part does not give.
  void RequireEveryMember(lir::TypeId type) const;
  // How a value of `declared` is laid out.
  auto LayOut(const Declared& declared) -> diag::Result<PlacedMembers>;
  // How a closure's captures are laid out, after the library's part of it.
  auto LayOutCaptures(lir::ClosureId id) -> diag::Result<PlacedMembers>;
  // The low `bytes` bytes of `value`, as an integer of that width.
  auto Int(std::uint64_t value, std::size_t bytes) -> llvm::Constant*;
  // The address of `name` as a NUL-terminated constant.
  auto NameConstant(std::string_view name) -> llvm::Constant*;
  // A body a declaration's values are built or ended by, this unit's or
  // another's, linked under `symbol`: it takes the value and answers nothing.
  auto ValueFunction(const std::string& symbol) -> llvm::Function*;
  auto DeclaredClass(lir::ClassId id) const -> Declared;

  std::unique_ptr<llvm::LLVMContext> context_;
  std::unique_ptr<llvm::Module> module_;
  const lir::CompilationUnit* unit_;
  bool should_emit_lifetime_markers_;
  std::unique_ptr<CodeGenDebugInfo> debug_info_;
  CodeGenTypes types_;
  CodeGenValueTypes value_types_;
  // The LLVM function of each of the unit's, by its identity, and none for one
  // nothing has referred to yet.
  std::vector<llvm::Function*> functions_;
  // The function the library enters each of them by, where one was asked for.
  std::unordered_map<lir::FunctionId, llvm::Function*> by_address_;
  // The functions of this module's alone, by the name each is linked under,
  // that nothing has referred to yet, as clang's `DeferredDecls`.
  std::unordered_map<std::string_view, lir::FunctionId> deferred_functions_;
  // Those something refers to and whose bodies are still to be generated, as
  // clang's `DeferredDeclsToEmit`.
  std::vector<lir::FunctionId> deferred_functions_to_emit_;
  std::unordered_map<lir::ConstantId, llvm::GlobalVariable*> constants_;
  std::unordered_map<lir::TypeId, PlacedMembers> placed_members_;
};

}  // namespace lyra::backend::llvm_backend
