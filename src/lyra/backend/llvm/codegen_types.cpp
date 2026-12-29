#include "lyra/backend/llvm/codegen_types.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/IR/Attributes.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/Support/Alignment.h>
#include <llvm/Support/Casting.h>

#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/constant_record.hpp"
#include "lyra/backend/llvm/fn_abi.hpp"
#include "lyra/backend/llvm/llvm_fn_abi.hpp"
#include "lyra/backend/llvm/machine_signature.hpp"
#include "lyra/backend/llvm/type_realization.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/layout.hpp"
#include "lyra/value/scalar.hpp"

namespace lyra::backend::llvm_backend {

CodeGenTypes::CodeGenTypes(CodeGenModule& module)
    : ctx_(&module.Context()),
      unit_(&module.Unit()),
      ptr_ty_(llvm::PointerType::getUnqual(*ctx_)),
      span_ty_(
          llvm::StructType::get(
              *ctx_, {ptr_ty_, llvm::Type::getInt64Ty(*ctx_)})),
      bit_run_ty_(
          llvm::StructType::get(
              *ctx_, {ptr_ty_, llvm::Type::getInt64Ty(*ctx_)})),
      module_(&module) {
}

auto CodeGenTypes::Void() const -> llvm::Type* {
  return llvm::Type::getVoidTy(*ctx_);
}

auto CodeGenTypes::Map(lir::TypeId id) -> llvm::Type* {
  if (auto it = cache_.find(id); it != cache_.end()) {
    return it->second;
  }
  // An address, which is the whole of what a machine register holds for such a
  // type. The arms below are grouped by why a type answers this way: a value
  // held where its bytes lie, whether this backend lays them out or the
  // runtime realizes the value as an object of its own; storage whose every
  // operation consumes where it lives; and a value that already is an address.
  const auto address = [&](const auto&) -> llvm::Type* { return ptr_ty_; };
  llvm::Type* mapped = unit_->types.Get(id).Visit(
      Overloaded{
          // The machine types, which name themselves: what a target's own type
          // system spells is what the target computes with.
          [&](const lir::VoidType&) -> llvm::Type* { return Void(); },
          [&](const lir::MachineBoolType&) -> llvm::Type* {
            return llvm::Type::getInt1Ty(*ctx_);
          },
          [&](const lir::MachineIntType& m) -> llvm::Type* {
            return llvm::IntegerType::get(*ctx_, lir::BitsOf(m.width));
          },
          [&](const lir::MachineFloatType& m) -> llvm::Type* {
            switch (m.width) {
              case support::FloatWidth::k32:
                return llvm::Type::getFloatTy(*ctx_);
              case support::FloatWidth::k64:
                return llvm::Type::getDoubleTy(*ctx_);
            }
            throw InternalError("llvm codegen: unknown FloatWidth");
          },
          // A view is where the values it names lie and how many there are.
          [&](const lir::MachineSpanType&) -> llvm::Type* { return span_ty_; },
          [&](const lir::MachineCStringType& t) { return address(t); },
          // The machine family's callable axis. The signature it carries is
          // what a call made through it is compiled against, not part of the
          // address itself, which is why the address is all this maps to.
          [&](const lir::MachineFunctionType& t) { return address(t); },

          // An integral value is the bytes its type lays it out in, built in
          // storage this backend sizes from the type and held where they lie.
          [&](const lir::IntegralType& t) { return address(t); },
          // A real is the IEEE value of its width, laid out here as that
          // float and held where it lies, as an integral value is.
          [&](const lir::RealType& t) { return address(t); },
          // An array is its elements one after another, laid out here from the
          // type and held where they lie.
          [&](const lir::ArrayType& t) { return address(t); },
          // A reference owning nothing is held where the address it is lies,
          // as every value of the design is, which is what lets a variable's
          // cell and a container hold one as they hold any other.
          [&](const lir::UnmanagedRefType& t) { return address(t); },
          // A tuple and a record, which this backend lays out itself from
          // their components and members; each is held where it lies, like
          // every value above.
          [&](const lir::TupleType& t) { return address(t); },
          [&](const lir::RecordType& t) { return address(t); },
          // A structure of machine data, which this backend lays out as C
          // does, and which is reached where it lies.
          [&](const lir::MachineStructType& t) { return address(t); },
          // A type the library declares, whose shape is the library's: a
          // value or an object of its own held where it lies -- a write in
          // progress, a reference, a net's driver among them -- or storage and
          // facilities it keeps, consumed where they live, as the cells a
          // declaration installs over a value are.
          [&](const lir::LibraryType& t) { return address(t); },

          // Storage, whose operations consume where it lives rather than what
          // it holds: a node of the object tree and a closure's captures.
          [&](const lir::ObjectType& t) { return address(t); },
          [&](const lir::ClosureType& t) { return address(t); },
          [&](const lir::ErasedCallableType& t) { return address(t); },

          // A value that already is an address: a handle onto storage of some
          // other lifetime, an execution's own frame, or -- for a class handle
          // (LRM 8.3) -- a value whose whole content is what it refers to.
          [&](const lir::PointerType& t) { return address(t); },
          [&](const lir::ManagedRefType& t) { return address(t); },
          [&](const lir::CoroutineType& t) { return address(t); },
      });
  cache_.emplace(id, mapped);
  return mapped;
}

auto CodeGenTypes::ImmediateType(lir::TypeId type) const -> llvm::Type* {
  const std::optional<lir::Holding> held = unit_->types.Get(type).HeldAs();
  const auto* scalar =
      held.has_value() ? std::get_if<value::Scalar>(&*held) : nullptr;
  if (scalar == nullptr) {
    throw InternalError(
        "llvm codegen: a value that is no scalar is asked for as an immediate "
        "-- please report this as a bug");
  }
  return std::visit(
      Overloaded{
          [&](const value::IntegralScalar& integral) -> llvm::Type* {
            llvm::Type* const plane = llvm::IntegerType::get(
                *ctx_, static_cast<unsigned>(
                           8 * value::PlaneBytesFor(integral.width)));
            switch (integral.states) {
              case value::StateDomain::kTwoState:
                return plane;
              case value::StateDomain::kFourState:
                return llvm::StructType::get(*ctx_, {plane, plane});
            }
            throw InternalError("llvm codegen: unknown state domain");
          },
          [&](const value::RealScalar& real) -> llvm::Type* {
            switch (real.width) {
              case support::FloatWidth::k32:
                return llvm::Type::getFloatTy(*ctx_);
              case support::FloatWidth::k64:
                return llvm::Type::getDoubleTy(*ctx_);
            }
            throw InternalError("llvm codegen: unknown FloatWidth");
          },
          [&](const value::UnmanagedRefScalar&) -> llvm::Type* {
            return ptr_ty_;
          }},
      *scalar);
}

namespace {

// Where plane `plane` of the pair `pair` lies, the pair lying at `at`: its two
// registers are of one type and lie side by side.
auto PlaneAt(
    llvm::IRBuilderBase& builder, llvm::StructType* pair, unsigned plane,
    llvm::Value* at) -> llvm::Value* {
  const unsigned bytes = pair->getElementType(plane)->getIntegerBitWidth() / 8;
  return plane == 0
             ? at
             : builder.CreateConstInBoundsGEP1_64(
                   builder.getInt8Ty(), at, std::uint64_t{plane} * bytes);
}

}  // namespace

// A pair is read and written a register at a time, as rustc reads a
// `ScalarPair`, since LLVM keeps a structure loaded whole from being split.
auto CodeGenTypes::LoadImmediate(
    llvm::IRBuilderBase& builder, lir::TypeId type, llvm::Value* at)
    -> llvm::Value* {
  llvm::Type* const immediate = ImmediateType(type);
  const llvm::Align align(LayoutOf(type).layout.align);
  auto* const pair = llvm::dyn_cast<llvm::StructType>(immediate);
  if (pair == nullptr) {
    return builder.CreateAlignedLoad(immediate, at, align);
  }
  llvm::Value* loaded = llvm::PoisonValue::get(pair);
  for (unsigned plane = 0; plane < pair->getNumElements(); ++plane) {
    loaded = builder.CreateInsertValue(
        loaded,
        builder.CreateAlignedLoad(
            pair->getElementType(plane), PlaneAt(builder, pair, plane, at),
            align),
        {plane});
  }
  return loaded;
}

void CodeGenTypes::StoreImmediate(
    llvm::IRBuilderBase& builder, lir::TypeId type, llvm::Value* immediate,
    llvm::Value* at) {
  const llvm::Align align(LayoutOf(type).layout.align);
  auto* const pair = llvm::dyn_cast<llvm::StructType>(immediate->getType());
  if (pair == nullptr) {
    builder.CreateAlignedStore(immediate, at, align);
    return;
  }
  for (unsigned plane = 0; plane < pair->getNumElements(); ++plane) {
    builder.CreateAlignedStore(
        builder.CreateExtractValue(immediate, {plane}),
        PlaneAt(builder, pair, plane, at), align);
  }
}

auto CodeGenTypes::ExtensionOf(lir::TypeId type) const -> ArgExtension {
  const auto* integer = unit_->types.Get(type).As<lir::MachineIntType>();
  if (integer == nullptr) {
    return ArgExtension::kZero;
  }
  switch (integer->signedness) {
    case lir::Signedness::kSigned:
      return ArgExtension::kSign;
    case lir::Signedness::kUnsigned:
      return ArgExtension::kZero;
  }
  throw InternalError("llvm codegen: unknown signedness");
}

namespace {

// What an argument is handed over as, appended to `params`: a structure's
// fields one after another, each expanded in turn, and any other as itself --
// what each call hands over once it expands its arguments, as clang's
// `ABIArgInfo::Expand` expands a structure.
void AppendExpanded(MachineParam argument, std::vector<MachineParam>& params) {
  auto* structure = llvm::dyn_cast<llvm::StructType>(argument.type);
  if (structure == nullptr) {
    params.push_back(argument);
    return;
  }
  for (llvm::Type* field : structure->elements()) {
    AppendExpanded(
        MachineParam{.type = field, .extension = ArgExtension::kZero}, params);
  }
}

}  // namespace

auto CodeGenTypes::ParamsOf(const LlvmFnAbi& abi) const
    -> std::vector<MachineParam> {
  // What an entry is told of a type crosses as machine values of its own: a
  // width as a count, a signedness and a state domain as a flag each, and the
  // constant of a type, of its operations or of what a net asks of it,
  // and the function taking some of a value's positions, as its address.
  const MachineParam count{
      .type = llvm::Type::getInt64Ty(*ctx_), .extension = ArgExtension::kZero};
  const MachineParam flag{
      .type = llvm::Type::getInt1Ty(*ctx_), .extension = ArgExtension::kZero};
  const MachineParam address{.type = ptr_ty_, .extension = ArgExtension::kZero};
  std::vector<MachineParam> params;
  const auto type_arg = [&](const TypeArg& told) {
    std::visit(
        Overloaded{
            [&](const TypeConstantArg&) { params.push_back(address); },
            [&](const TypeExtentArg&) {
              params.push_back(count);
              params.push_back(flag);
            },
            [&](const ElementTypeArg&) { params.push_back(address); },
            [&](const TakePositionsArg&) { params.push_back(address); },
            [&](const OperationsArg&) { params.push_back(address); }},
        told);
  };
  std::visit(
      Overloaded{
          [](const NoImplicitArg&) {},
          [&](const WidthMetadataArg&) { params.push_back(count); },
          [&](const TypeAndNetWitnessesArg&) {
            params.push_back(address);
            params.push_back(address);
          },
          [&](const TypeMetadataArg& held) {
            for (const TypeArg& told : held.args) {
              type_arg(told);
            }
          }},
      abi.implicit_arg);
  for (std::size_t i = 0; i <= abi.args.size(); ++i) {
    if (abi.named_part.has_value() && abi.named_part->before == i) {
      params.push_back(count);
    }
    if (i == abi.args.size()) {
      break;
    }
    AppendExpanded(
        MachineParam{
            .type = abi.args[i].type, .extension = abi.args[i].extension},
        params);
    std::visit(
        Overloaded{
            [](const PassDirect&) {}, [](const PassImmediate&) {},
            [&](const PassWithExtent&) {
              params.push_back(count);
              params.push_back(flag);
            },
            [&](const PassWithShape&) {
              params.push_back(count);
              params.push_back(flag);
              params.push_back(flag);
            },
            [&](const PassWithType&) { params.push_back(address); },
            [&](const PassWithWidth&) { params.push_back(count); },
            [&](const PassWithCount&) { params.push_back(count); }},
        abi.args[i].mode);
  }
  for (const TypeArg& told : abi.type_args) {
    type_arg(told);
  }
  // Storage the caller gives for the answer is handed last.
  std::visit(
      Overloaded{
          [](const ReturnDirect&) {}, [](const ReturnImmediate&) {},
          [&](const ReturnIndirect&) { params.push_back(address); }},
      abi.ret);
  return params;
}

auto CodeGenTypes::GetFunctionType(const LlvmFnAbi& abi)
    -> llvm::FunctionType* {
  std::vector<llvm::Type*> params;
  for (const MachineParam& param : ParamsOf(abi)) {
    params.push_back(param.type);
  }
  llvm::Type* const returned = std::visit(
      Overloaded{
          [](const ReturnDirect& direct) { return direct.type; },
          [&](const ReturnImmediate& immediate) {
            return ImmediateType(immediate.type);
          },
          [](const ReturnIndirect& indirect) { return indirect.returned; }},
      abi.ret);
  return llvm::FunctionType::get(returned, params, false);
}

auto CodeGenTypes::AttributesOf(const LlvmFnAbi& abi) -> llvm::AttributeList {
  std::vector<llvm::AttributeSet> params;
  for (const MachineParam& param : ParamsOf(abi)) {
    params.push_back(ExtensionAttributes(param.type, param.extension));
  }
  const llvm::AttributeSet returned = std::visit(
      Overloaded{
          [](const ReturnDirect& direct) {
            return ExtensionAttributes(direct.type, direct.extension);
          },
          [&](const ReturnImmediate& immediate) {
            return ExtensionAttributes(
                ImmediateType(immediate.type), ArgExtension::kZero);
          },
          [](const ReturnIndirect& indirect) {
            return ExtensionAttributes(indirect.returned, ArgExtension::kZero);
          }},
      abi.ret);
  return llvm::AttributeList::get(
      *ctx_, llvm::AttributeSet{}, returned, params);
}

auto CodeGenTypes::RequiredIntegralShapeOf(lir::TypeId type) const
    -> value::IntegralShape {
  const std::optional<value::IntegralShape> shape = IntegralShapeOf(type);
  if (!shape.has_value()) {
    throw InternalError(
        "llvm codegen: the width, the signedness or the states of a type "
        "that is not integral are asked for -- please report this as a bug");
  }
  return *shape;
}

auto CodeGenTypes::IntegralShapeOf(lir::TypeId type) const
    -> std::optional<value::IntegralShape> {
  const auto* integral = unit_->types.Get(type).As<lir::IntegralType>();
  if (integral == nullptr) {
    return std::nullopt;
  }
  return ShapeOf(*integral);
}

auto CodeGenTypes::LayoutOf(lir::TypeId type) -> support::ObjectLayout {
  const std::optional<lir::Holding> held = unit_->types.Get(type).HeldAs();
  if (!held.has_value()) {
    // C data lies in the storage stated for it, and a structure of the library
    // as the library lays it out.
    if (const auto* library = unit_->types.Get(type).As<lir::LibraryType>()) {
      if (const std::optional<support::ObjectLayout> stated =
              support::ObjectStorageOf(library->decl)) {
        return *stated;
      }
      if (lir::ComponentTypes(*unit_, type).has_value()) {
        return LayoutOfLibraryProduct(type).storage;
      }
    }
    return MachineDataLayout(type);
  }
  return std::visit(
      Overloaded{
          [](const value::Scalar& scalar) -> support::ObjectLayout {
            return {
                .layout = value::FactsOf(scalar).layout, .needs_end = false};
          },
          // A pointer owning what it points at is that address.
          [&](const lir::OwnedStorageAddress&) -> support::ObjectLayout {
            return {
                .layout = {.size = sizeof(void*), .align = alignof(void*)},
                .needs_end = lir::NeedsEnd(*unit_, type)};
          },
          // A closure is as large as its captures are placed, which is the
          // module's to say.
          [&](const lir::ClosureStorage&) -> support::ObjectLayout {
            return {
                .layout = module_->ClosureLayout(type),
                .needs_end = lir::NeedsEnd(*unit_, type)};
          },
          // A value laid out by its type is as large as its parts are placed.
          [&](const lir::LaidOutByType&) -> support::ObjectLayout {
            // A container is the record its core keeps its elements in, the
            // storage its declaration states.
            if (const auto* library =
                    unit_->types.Get(type).As<lir::LibraryType>()) {
              return *support::ObjectStorageOf(library->decl);
            }
            return std::visit(
                Overloaded{
                    [](const ProductLayout* product) {
                      return product->storage;
                    },
                    [](const ArrayLayout* array) { return array->storage; },
                    [](const TaggedUnionFields* overlay) {
                      return overlay->storage;
                    }},
                FieldsOf(type));
          },
          // An object of the library's takes the storage stated for it.
          [](const support::RuntimeObject& object) -> support::ObjectLayout {
            return HolderStorageOf(object);
          }},
      *held);
}

auto CodeGenTypes::PromiseLayoutOf(std::optional<lir::TypeId> answer)
    -> value::ProductLayout {
  std::vector<support::Layout> parts{
      HolderStorageOf(support::LibraryObject::kPromise).layout};
  if (answer.has_value()) {
    parts.push_back(LayoutOf(*answer).layout);
  }
  return value::ProductLayoutOf(parts);
}

auto CodeGenTypes::FieldsOf(lir::TypeId laid_out) -> FieldsShape {
  const auto placed_by_nothing = []() -> FieldsShape {
    throw InternalError(
        "llvm codegen: how parts are placed asked of a type not laid out by "
        "its type -- please report this as a bug");
  };
  return unit_->types.Get(laid_out).Visit(
      Overloaded{
          [&](const lir::ArrayType&) -> FieldsShape {
            return &LayoutOfArray(laid_out);
          },
          [&](const lir::TupleType&) -> FieldsShape {
            return &LayoutOfProduct(laid_out);
          },
          [&](const lir::MachineStructType&) -> FieldsShape {
            return &LayoutOfProduct(laid_out);
          },
          [&](const lir::LibraryType&) -> FieldsShape {
            return &LayoutOfLibraryProduct(laid_out);
          },
          [&](const lir::RecordType& r) -> FieldsShape {
            switch (lir::RecordKindOf(*unit_, r.declaration)) {
              case lir::RecordKind::kStruct:
                return &LayoutOfProduct(laid_out);
              case lir::RecordKind::kTaggedUnion:
                return &LayoutOfTaggedUnion(laid_out);
            }
            throw InternalError("llvm codegen: unknown record kind");
          },
          // A scalar, an address, a view, or a declaration reached through a
          // handle has no parts placed here.
          [&](const lir::IntegralType&) { return placed_by_nothing(); },
          [&](const lir::RealType&) { return placed_by_nothing(); },
          [&](const lir::MachineSpanType&) { return placed_by_nothing(); },
          [&](const lir::MachineCStringType&) { return placed_by_nothing(); },
          [&](const lir::MachineBoolType&) { return placed_by_nothing(); },
          [&](const lir::MachineIntType&) { return placed_by_nothing(); },
          [&](const lir::MachineFloatType&) { return placed_by_nothing(); },
          [&](const lir::VoidType&) { return placed_by_nothing(); },
          [&](const lir::PointerType&) { return placed_by_nothing(); },
          [&](const lir::ManagedRefType&) { return placed_by_nothing(); },
          [&](const lir::UnmanagedRefType&) { return placed_by_nothing(); },
          [&](const lir::CoroutineType&) { return placed_by_nothing(); },
          [&](const lir::MachineFunctionType&) { return placed_by_nothing(); },
          [&](const lir::ErasedCallableType&) { return placed_by_nothing(); },
          [&](const lir::ObjectType&) { return placed_by_nothing(); },
          [&](const lir::ClosureType&) { return placed_by_nothing(); }});
}

auto CodeGenTypes::MachineDataLayout(lir::TypeId type)
    -> support::ObjectLayout {
  using Laid = support::ObjectLayout;
  const lir::Type& ty = unit_->types.Get(type);
  const auto bytes = [](std::size_t size) -> Laid {
    return Laid{.layout = {.size = size, .align = size}, .needs_end = false};
  };
  // A raw pointer, a C string and a code address are each an address, and end
  // nothing they point at.
  const auto address = []() -> Laid {
    return Laid{
        .layout = {.size = sizeof(void*), .align = alignof(void*)},
        .needs_end = false};
  };
  const auto not_owned = [&]() -> Laid {
    throw InternalError(
        std::format(
            "llvm codegen: storage asked of a {}, whose values are not owned "
            "-- please report this as a bug",
            ty.KindName()));
  };
  return ty.Visit(
      Overloaded{
          [&](const lir::MachineIntType& m) {
            return bytes(lir::BitsOf(m.width) / 8U);
          },
          [&](const lir::MachineFloatType& m) {
            return bytes(support::BitsOf(m.width) / 8U);
          },
          // A machine boolean is one byte, as C's `bool` is.
          [&](const lir::MachineBoolType&) { return bytes(1); },
          [&](const lir::PointerType&) { return address(); },
          [&](const lir::MachineCStringType&) { return address(); },
          [&](const lir::MachineFunctionType&) { return address(); },
          // One the library keeps elsewhere is held as where it lies.
          [&](const lir::LibraryType& library) {
            return std::holds_alternative<support::StorageElsewhere>(
                       support::DeclarationOf(library.decl).holding)
                       ? address()
                       : not_owned();
          },
          // A structure of machine data is its members one after another, as
          // C lays them out (LRM Annex H.7.8), and ends none of them.
          [&](const lir::MachineStructType&) -> Laid {
            return LayoutOfProduct(type).storage;
          },
          // Every other type is a value some holder holds, or no storage at
          // all.
          [&](const lir::MachineSpanType&) { return not_owned(); },
          [&](const lir::IntegralType&) { return not_owned(); },
          [&](const lir::RealType&) { return not_owned(); },
          [&](const lir::ArrayType&) { return not_owned(); },
          [&](const lir::TupleType&) { return not_owned(); },
          [&](const lir::RecordType&) { return not_owned(); },
          [&](const lir::VoidType&) { return not_owned(); },
          [&](const lir::ManagedRefType&) { return not_owned(); },
          [&](const lir::UnmanagedRefType&) { return not_owned(); },
          [&](const lir::CoroutineType&) { return not_owned(); },
          [&](const lir::ErasedCallableType&) { return not_owned(); },
          [&](const lir::ObjectType&) { return not_owned(); },
          [&](const lir::ClosureType&) { return not_owned(); }});
}

// The library walks every whole array by the layout it states, so that
// statement is the one read here. An array ends as its elements do.
auto CodeGenTypes::LayoutOfArray(lir::TypeId array) -> const ArrayLayout& {
  if (const auto found = arrays_.find(array); found != arrays_.end()) {
    return found->second;
  }
  const auto* stated = unit_->types.Get(array).As<lir::ArrayType>();
  if (stated == nullptr) {
    throw InternalError(
        "llvm codegen: an array layout asked of a type that is no array -- "
        "please report this as a bug");
  }
  const lir::TypeId element_type = stated->element;
  const std::uint64_t count = stated->size;
  const support::ObjectLayout element = LayoutOf(element_type);
  const value::SequenceLayout laid =
      value::SequenceLayoutOf(element.layout, count);
  return arrays_
      .emplace(
          array,
          ArrayLayout{
              .element = element_type,
              .count = count,
              .stride = laid.stride,
              .storage =
                  {.layout = laid.whole,
                   .needs_end = lir::NeedsEnd(*unit_, array)}})
      .first->second;
}

auto CodeGenTypes::LayoutOfTaggedUnion(lir::TypeId tagged_union)
    -> const TaggedUnionFields& {
  if (const auto found = tagged_unions_.find(tagged_union);
      found != tagged_unions_.end()) {
    return found->second;
  }
  const std::optional<std::span<const lir::TypeId>> members =
      lir::OverlaidMembers(*unit_, tagged_union);
  if (!members.has_value()) {
    throw InternalError(
        "llvm codegen: a tagged union's layout asked of a type that is no "
        "tagged "
        "union");
  }
  const value::TaggedUnionLayout tagged =
      value::TaggedUnionLayoutOf(OverlayOf(*members), members->size());
  return tagged_unions_
      .emplace(
          tagged_union,
          TaggedUnionFields{
              .members = {members->begin(), members->end()},
              .tag = tagged.tag,
              .storage =
                  {.layout = tagged.whole,
                   .needs_end = lir::NeedsEnd(*unit_, tagged_union)}})
      .first->second;
}

auto CodeGenTypes::TagOf(lir::TypeId tagged) -> value::TagPlacement {
  return LayoutOfTaggedUnion(tagged).tag;
}

auto CodeGenTypes::OverlayOf(std::span<const lir::TypeId> members)
    -> support::Layout {
  return value::OverlayLayoutOf(
      members | std::views::transform([&](lir::TypeId member) {
        return LayoutOf(member).layout;
      }));
}

auto CodeGenTypes::LayoutOfProduct(lir::TypeId product)
    -> const ProductLayout& {
  if (const auto found = products_.find(product); found != products_.end()) {
    return found->second;
  }
  const std::optional<std::span<const lir::TypeId>> components =
      lir::ProductElements(*unit_, product);
  if (!components.has_value()) {
    throw InternalError(
        "llvm codegen: a product layout asked of a type that is no product");
  }
  std::vector<support::ObjectLayout> held;
  held.reserve(components->size());
  for (const lir::TypeId component : *components) {
    held.push_back(LayoutOf(component));
  }
  value::ProductLayout laid = value::ProductLayoutOf(
      held | std::views::transform(&support::ObjectLayout::layout));
  ProductLayout layout{
      .components = {components->begin(), components->end()},
      .offsets = std::move(laid.offsets),
      .storage = {
          .layout = laid.whole, .needs_end = lir::NeedsEnd(*unit_, product)}};
  return products_.emplace(product, std::move(layout)).first->second;
}

// A structure of the library lies where the host's C++ compiler laid it out,
// which the library's own declaration of it says.
auto CodeGenTypes::LayoutOfLibraryProduct(lir::TypeId product)
    -> const ProductLayout& {
  if (const auto found = products_.find(product); found != products_.end()) {
    return found->second;
  }
  const std::optional<std::span<const lir::TypeId>> components =
      lir::ComponentTypes(*unit_, product);
  if (!components.has_value()) {
    throw InternalError(
        "llvm codegen: a part of a structure of the library is reached that "
        "no unit states the members of -- please report this as a bug");
  }
  const LibraryRecordLayout record = LayoutOfLibraryRecord(
      unit_->types.Get(product).Get<lir::LibraryType>().decl);
  // A structure a holder keeps a value of takes the storage stated for the
  // value; one only reached where it lies takes what the compiler gave it.
  ProductLayout layout{
      .components = {components->begin(), components->end()},
      .offsets = {},
      .storage = unit_->types.Get(product).HeldAs().has_value()
                     ? LayoutOf(product)
                     : support::ObjectLayout{
                           .layout = record.layout, .needs_end = false}};
  for (const FieldLayout& field : record.fields) {
    layout.offsets.push_back(field.offset);
  }
  return products_.emplace(product, std::move(layout)).first->second;
}

auto HolderStorageOf(const support::RuntimeObject& object)
    -> support::ObjectLayout {
  const std::optional<support::ObjectLayout> stated =
      support::StatedStorageOf(object);
  if (!stated.has_value()) {
    throw InternalError(
        "llvm codegen: a holder gives storage to an object no storage is "
        "stated for -- please report this as a bug");
  }
  return *stated;
}

}  // namespace lyra::backend::llvm_backend
