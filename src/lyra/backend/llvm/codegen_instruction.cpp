#include <array>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/Type.h>

#include "lyra/backend/llvm/codegen_function.hpp"
#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/codegen_types.hpp"
#include "lyra/backend/llvm/integral_planes.hpp"
#include "lyra/backend/llvm/llvm_fn_abi.hpp"
#include "lyra/backend/llvm/runtime_entry.hpp"
#include "lyra/backend/llvm/target_lowering.hpp"
#include "lyra/backend/llvm/type_realization.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/integral_constant.hpp"
#include "lyra/lir/place_query.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/runtime/object_layout.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/declared_member_storage.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/support/value_step.hpp"
#include "lyra/value/integral.hpp"

namespace lyra::backend::llvm_backend {

namespace {

// How many steps at the end of `place` select bits. Bits have no parts but
// bits, so every step after the first of them selects bits too.
auto SlicesEnding(const lir::Place& place) -> std::size_t {
  return static_cast<std::size_t>(std::ranges::distance(
      place.chain | std::views::reverse |
      std::views::take_while([](const lir::Projection& step) {
        return std::holds_alternative<lir::SliceProjection>(step);
      })));
}

// `place` with only its first `kept` steps.
auto PrefixOf(const lir::Place& place, std::size_t kept) -> lir::Place {
  return lir::Place{
      .base = place.base,
      .chain = {
          place.chain.begin(),
          place.chain.begin() + static_cast<std::ptrdiff_t>(kept)}};
}

// The constant `operand` names, where the unit lays it out as data: one of the
// unit's constants, or a real. Any other operand is built where it lies.
auto ConstantNamedBy(
    const lir::CompilationUnit& unit, const lir::Operand& operand)
    -> std::optional<lir::Constant> {
  using Answer = std::optional<lir::Constant>;
  return std::visit(
      Overloaded{
          [&](const lir::ConstantRef& c) -> Answer {
            return unit.constants.Get(c.constant).value;
          },
          [](const lir::FloatConst& c) -> Answer {
            return lir::Constant{lir::ConstantFloating{.value = c.value}};
          },
          [](const lir::Use&) -> Answer { return std::nullopt; },
          [](const lir::IntConst&) -> Answer { return std::nullopt; },
          [](const lir::StrConst&) -> Answer { return std::nullopt; },
          [](const lir::NullConst&) -> Answer { return std::nullopt; },
          [](const lir::BoolConst&) -> Answer { return std::nullopt; },
          [](const lir::VoidConst&) -> Answer { return std::nullopt; },
          [](const lir::LayoutConst&) -> Answer { return std::nullopt; },
          [](const lir::AddressConst&) -> Answer { return std::nullopt; },
          [](const lir::PromiseAddress&) -> Answer { return std::nullopt; }},
      operand);
}

// The value of `type` built of `parts` as data, where each part is a constant
// the unit lays out and a copy of the value is its bytes: what clang requires
// of an initializer it copies out of a constant (`CGExprAgg`).
auto AggregateAsData(
    const lir::CompilationUnit& unit, lir::TypeId type,
    std::span<const lir::AggregateOperand> parts)
    -> std::optional<lir::Constant> {
  if (!std::holds_alternative<lir::TrivialStep>(
          lir::StepOf(unit, type, support::ValueStep::kCopy))) {
    return std::nullopt;
  }
  std::vector<lir::Constant> data;
  data.reserve(parts.size());
  for (const lir::AggregateOperand& part : parts) {
    std::optional<lir::Constant> constant = std::visit(
        Overloaded{
            [&](const lir::CopyOperand& copied) {
              return ConstantNamedBy(unit, copied.value);
            },
            [&](const lir::MoveOperand& moved) {
              return ConstantNamedBy(unit, moved.value);
            }},
        part);
    if (!constant) {
      return std::nullopt;
    }
    data.push_back(*std::move(constant));
  }
  if (unit.types.Get(type).Is<lir::UnpackedArrayType>()) {
    return lir::Constant{lir::ConstantArray{.elements = std::move(data)}};
  }
  return lir::Constant{lir::ConstantRecord{.parts = std::move(data)}};
}

// The type of the part at `index` of a value whose type places its parts as
// `fields` says.
auto PartTypeAt(const FieldsShape& fields, std::size_t index) -> lir::TypeId {
  return std::visit(
      Overloaded{
          [&](const ProductLayout* product) {
            return product->components[index];
          },
          [](const ArrayLayout* array) { return array->element; },
          [](const TaggedUnionFields*) -> lir::TypeId {
            throw InternalError(
                "llvm codegen: an aggregate is built of a tagged union, whose "
                "member only its own build names -- please report this as a "
                "bug");
          }},
      fields);
}

}  // namespace

namespace {

template <typename... Args>
auto Unsupported(base::DiagFormatFor<Args...> format, Args&&... args)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      diag::DiagCode::kUnsupportedExpressionForm, format,
      std::forward<Args>(args)...);
}

}  // namespace

auto CodeGenFunction::LowerInstrInto(const lir::Instr& instr)
    -> diag::Result<void> {
  using Done = diag::Result<void>;
  // A statement's lowering answers no value, so only whether it failed is
  // kept.
  const auto done = [](diag::Result<llvm::Value*> lowered) -> Done {
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    return {};
  };
  return std::visit(
      Overloaded{
          [&](const lir::AssignInstr& assign) -> Done {
            return LowerAssignInto(assign);
          },
          [&](const lir::StoreInstr& store) -> Done {
            return done(LowerStore(store));
          },
          [&](const lir::StorageInstr& storage) -> Done {
            LowerStorage(storage);
            return {};
          },
          [&](const lir::EndVariableInstr& ended) -> Done {
            return done(LowerEndVariable(ended));
          },
          [&](const lir::BeginStorageInstr& begun) -> Done {
            return done(LowerBeginStorage(begun));
          },
          [&](const lir::EndStorageInstr& ended) -> Done {
            return done(LowerEndStorage(ended));
          },
          [&](const lir::SetObjectClassInstr& set) -> Done {
            return done(LowerSetObjectClass(set));
          },
          [&](const lir::SetDiscriminantInstr& set) -> Done {
            return done(LowerSetDiscriminant(set));
          },
          [&](const lir::EndAndReplaceInstr& replaced) -> Done {
            return LowerEndAndReplaceInto(replaced);
          }},
      instr.data);
}

auto CodeGenFunction::LowerAssignInto(const lir::AssignInstr& assign)
    -> diag::Result<void> {
  auto destination = ResolveDestination(assign.destination);
  if (!destination) {
    return std::unexpected(std::move(destination.error()));
  }
  auto made = LowerRvalue(assign.value, *destination);
  if (!made) {
    return std::unexpected(std::move(made.error()));
  }
  StoreInto(*destination, *made, builder_);
  return {};
}

auto CodeGenFunction::LowerEndAndReplaceInto(
    const lir::EndAndReplaceInstr& replaced) -> diag::Result<void> {
  auto address = ResolvePlaceAddress(replaced.place, PlaceAccess::kWrite);
  if (!address) {
    return std::unexpected(std::move(address.error()));
  }
  const PlaceRef place{
      .address = *address,
      .type = lir::PlaceType(module_->Unit(), *fn_, replaced.place)};
  const std::array<llvm::Value*, 1> lies{place.address};
  if (auto ended = module_->EmitStep(
          builder_, place.type, support::ValueStep::kEnd, lies);
      !ended) {
    return ended;
  }
  auto made = LowerRvalue(replaced.value, place);
  if (!made) {
    return std::unexpected(std::move(made.error()));
  }
  StoreInto(place, *made, builder_);
  return {};
}

auto CodeGenFunction::LowerRvalue(
    const lir::Rvalue& value, const DestinationRef& destination)
    -> diag::Result<llvm::Value*> {
  using Lowered = diag::Result<llvm::Value*>;
  const lir::TypeId result_type = TypeOf(destination);
  return std::visit(
      Overloaded{
          [&](const lir::CallInstr& call) -> Lowered {
            return LowerCall(call, destination);
          },
          [&](const lir::UseInstr& use) -> Lowered {
            return LowerUse(use, destination);
          },
          [&](const lir::AggregateInstr& built) -> Lowered {
            return LowerAggregate(
                built, result_type, EnsureDestination(destination));
          },
          [&](const lir::TaggedUnionInstr& built) -> Lowered {
            return LowerTaggedUnion(
                built, result_type, EnsureDestination(destination));
          },
          [&](const lir::ClosureInstr& built) -> Lowered {
            return LowerClosure(
                built, result_type, EnsureDestination(destination));
          },
          [&](const lir::ArrayInstr& array) -> Lowered {
            return LowerArray(array, destination);
          },
          [&](const lir::DiscriminantInstr& read) -> Lowered {
            return LowerDiscriminant(read, result_type);
          },
          [&](const lir::LoadInstr& load) -> Lowered {
            if (SlicesEnding(load.place) != 0) {
              return LoadBits(
                  load.place, result_type, EnsureDestination(destination));
            }
            return LoadPlace(load.place, result_type);
          },
          [&](const lir::AddrOfInstr& addr) -> Lowered {
            return LowerAddrOf(
                addr, result_type, EnsureDestination(destination));
          },
          [&](const lir::BinaryInstr& binary) -> Lowered {
            return LowerBinary(
                binary, result_type, EnsureDestination(destination));
          },
          [&](const lir::UnaryInstr& unary) -> Lowered {
            return LowerUnary(
                unary, result_type, EnsureDestination(destination));
          },
          [&](const lir::CastInstr& cast) -> Lowered {
            return LowerCast(cast, result_type);
          },
          [&](const lir::VariableStorageInstr&) -> Lowered {
            return LowerVariableStorage();
          },
          [&](const lir::BeginVariableInstr& begun) -> Lowered {
            return LowerBeginVariable(begun);
          }},
      value);
}

// Reading a place answers with the value it holds, where it lies, whatever
// storage that is: a cell's contents are asked of the cell, and anything else
// is its own address. A value of a type held as itself is read out of that
// address.
auto CodeGenFunction::LoadPlace(
    const lir::Place& place, lir::TypeId result_type)
    -> diag::Result<llvm::Value*> {
  llvm::Type* const result = module_->Types().Map(result_type);
  auto wrapper = lowering_.WrapperPlaceOf(place);
  if (!wrapper) {
    return std::unexpected(std::move(wrapper.error()));
  }
  if (wrapper->has_value()) {
    const WrapperPlace& through = **wrapper;
    auto address = ResolvePlaceAddress(through.wrapper, PlaceAccess::kRead);
    if (!address) {
      return std::unexpected(std::move(address.error()));
    }
    return ContentsOf(through.domain, through.declared, *address);
  }
  auto address = ResolvePlaceAddress(place, PlaceAccess::kRead);
  if (!address) {
    return std::unexpected(std::move(address.error()));
  }
  if (const std::optional<support::ValueDomain> cell =
          lowering_.PlaceValueCellDomain(place, result_type)) {
    return ValueCellContents(*cell, *address);
  }
  if (module_->Types().HasAggregateEvaluationKind(result_type)) {
    return *address;
  }
  if (module_->Types().IsReadAsView(result_type)) {
    return ViewOver(
        *address, module_->Unit()
                      .types.Get(result_type)
                      .Get<lir::MachineArrayType>()
                      .size);
  }
  return builder_.CreateLoad(result, *address);
}

// A value lies at an offset in what holds it, or is reached through the
// address what holds it keeps at one.
auto CodeGenFunction::HeldAt(
    llvm::Value* storage, support::DeclaredMemberStorage held)
    -> std::optional<llvm::Value*> {
  return runtime::HeldContentsOf(held).transform(
      [&](const runtime::HeldContents& contents) {
        return HeldContentsAt(storage, contents);
      });
}

auto CodeGenFunction::HeldContentsAt(
    llvm::Value* storage, const runtime::HeldContents& contents)
    -> llvm::Value* {
  const auto at = [&](std::uint64_t offset) -> llvm::Value* {
    return builder_.CreateConstInBoundsGEP1_64(
        builder_.getInt8Ty(), storage, offset);
  };
  return std::visit(
      Overloaded{
          [&](const runtime::ContentsAt& lies) { return at(lies.offset); },
          [&](const runtime::ContentsIndirectAt& kept) -> llvm::Value* {
            llvm::PointerType* const pointer = module_->Types().Ptr();
            llvm::Value* const keeping = at(kept.offset);
            return builder_.CreateLoad(pointer, keeping);
          }},
      contents);
}

// Storage the design keeps is read where the library states its value lies:
// a cell's at an offset or through the address it keeps, and a net's through
// the address it keeps of what it shows, since that is its own value or
// another object's. This is the read the library's own accessor makes, which
// a C++ compiler inlines from the header defining it. A handle on storage
// somebody else keeps -- a reference, a driver -- and a cell keeping an object
// of the library's own hand their contents out through their own access.
auto CodeGenFunction::ContentsOf(
    support::ValueDomain domain, support::LibraryDecl declared,
    llvm::Value* wrapper) -> llvm::Value* {
  if (support::IsAddressOnly(declared)) {
    if (const std::optional<llvm::Value*> held = HeldAt(
            wrapper, support::LibraryStorageMember{
                         .decl = declared, .domain = domain})) {
      return *held;
    }
  }
  const std::array<llvm::Value*, 1> args{wrapper};
  llvm::Type* const result = module_->Types().Ptr();
  return CallEntry(
      RuntimeSymbol(domain, declared, support::BuiltinFn::kGet), result,
      Addresses(1), args);
}

auto CodeGenFunction::ValueCellContents(
    support::ValueDomain domain, llvm::Value* cell) -> llvm::Value* {
  if (const std::optional<llvm::Value*> held =
          HeldAt(cell, support::ValueCellMember{.domain = domain})) {
    return *held;
  }
  const std::array<llvm::Value*, 1> args{cell};
  llvm::Type* const result = module_->Types().Ptr();
  return CallEntry(
      RuntimeSymbol(domain, RuntimeOp::kValueCellLoad), result, Addresses(1),
      args);
}

// Writing a place mirrors reading one, and a write through a wrapper is what
// gives the write its meaning -- waking whoever subscribed to a cell, or giving
// one driver's value to the net it feeds, which shows what its drivers then
// determine -- which is why it is the wrapper that performs the write rather
// than a store to an address.
// What is stored crosses as a value the storage holds.
auto CodeGenFunction::LowerStore(const lir::StoreInstr& store)
    -> diag::Result<llvm::Value*> {
  if (SlicesEnding(store.place) != 0) {
    return StoreBits(store);
  }
  using Lowered = diag::Result<llvm::Value*>;
  auto form = lowering_.StoreFormOf(store);
  if (!form) {
    return std::unexpected(std::move(form.error()));
  }
  const lir::TypeId stored = OperandType(store.value);
  // The store `entry` carries out, made on `storage`.
  const auto stored_by = [&](const EntryCall& entry, llvm::Value* storage,
                             llvm::Value* value) -> Lowered {
    const LlvmFnAbi abi = AtMachineTypes(
        *module_, entry.abi, ReturnDirect{.type = module_->Types().Void()});
    const std::array<llvm::Value*, 2> values{storage, value};
    auto args = module_->BuildCallArgs(builder_, abi, values);
    if (!args) {
      return std::unexpected(std::move(args.error()));
    }
    return builder_.CreateCall(
        module_->RuntimeFunction(entry.symbol, abi), *args);
  };
  // The value, and then where the place lies, for what `at` does with both.
  const auto at_the_place = [&](const auto& at) -> Lowered {
    auto value = LowerOperand(store.value);
    if (!value) {
      return std::unexpected(std::move(value.error()));
    }
    auto address = ResolvePlaceAddress(store.place, PlaceAccess::kWrite);
    if (!address) {
      return std::unexpected(std::move(address.error()));
    }
    return at(*value, *address);
  };
  return std::visit(
      Overloaded{
          [&](const WrapperStore& wrapper) -> Lowered {
            auto address =
                ResolvePlaceAddress(wrapper.wrapper, PlaceAccess::kWrite);
            if (!address) {
              return std::unexpected(std::move(address.error()));
            }
            auto value = LowerOperand(store.value);
            if (!value) {
              return std::unexpected(std::move(value.error()));
            }
            return stored_by(wrapper.entry, *address, *value);
          },
          [&](const CellEntryStore& cell) -> Lowered {
            return at_the_place([&](llvm::Value* value, llvm::Value* address) {
              return stored_by(cell.entry, address, value);
            });
          },
          [&](const CellStore& cell) -> Lowered {
            return at_the_place(
                [&](llvm::Value* value, llvm::Value* address) -> Lowered {
                  auto assigned = AssignValue(
                      stored, value, HeldContentsAt(address, cell.contents));
                  if (!assigned) {
                    return std::unexpected(std::move(assigned.error()));
                  }
                  return nullptr;
                });
          },
          // A store writes into a value that is already there, so whatever
          // names that storage goes on naming it.
          [&](const AddressStore&) -> Lowered {
            return at_the_place(
                [&](llvm::Value* value, llvm::Value* address) -> Lowered {
                  if (!module_->Types().HasAggregateEvaluationKind(stored)) {
                    return builder_.CreateStore(value, address);
                  }
                  auto written = AssignValue(stored, value, address);
                  if (!written) {
                    return std::unexpected(std::move(written.error()));
                  }
                  return nullptr;
                });
          }},
      *form);
}

// Puts `operand` into the storage at `out`, a value of `type`, as a fill of
// zeros where it is a constant every byte of which is zero and the type is its
// bytes, rather than a copy of data the module would hold, as clang stores an
// all-zero initializer (`emitStoresForConstant` in
// `clang/lib/CodeGen/CGDecl.cpp`). Answers whether it did.
auto CodeGenFunction::FilledWithZeros(
    const lir::Operand& operand, lir::TypeId type, llvm::Value* out) -> bool {
  const auto* constant = std::get_if<lir::ConstantRef>(&operand);
  if (constant == nullptr ||
      !std::holds_alternative<lir::TrivialStep>(
          lir::StepOf(module_->Unit(), type, support::ValueStep::kCopy)) ||
      !module_->IsZeroConstant(constant->constant)) {
    return false;
  }
  const support::Layout layout = module_->Types().LayoutOf(type).layout;
  builder_.CreateMemSet(
      out, builder_.getInt8(0), layout.size, llvm::Align(layout.align));
  return true;
}

// A value moved where an assignment puts it: into a transient it is the one
// value still, as rustc moves an operand into an SSA local; into storage, one
// lying in storage moves there and nothing is left behind where it was made,
// and any other is stored there as the assignment puts it.
auto CodeGenFunction::LowerUse(
    const lir::UseInstr& use, const DestinationRef& destination)
    -> diag::Result<llvm::Value*> {
  if (const auto* place = std::get_if<PlaceRef>(&destination);
      place != nullptr &&
      FilledWithZeros(use.operand, place->type, place->address)) {
    return place->address;
  }
  auto value = LowerOperand(use.operand);
  if (!value) {
    return value;
  }
  return std::visit(
      Overloaded{
          [&](const PendingOperand&) { return value; },
          [&](const PlaceRef& place) -> diag::Result<llvm::Value*> {
            if (module_->Types().IsReadAsView(place.type)) {
              throw InternalError(
                  "llvm codegen: a sequence of machine values is built where "
                  "it is kept, never moved into storage -- please report this "
                  "as a bug");
            }
            if (!module_->Types().HasAggregateEvaluationKind(place.type)) {
              return value;
            }
            auto relocated = RelocateValue(place.type, *value, place.address);
            if (!relocated) {
              return std::unexpected(std::move(relocated.error()));
            }
            return place.address;
          }},
      destination);
}

// A place resolves to an address. A place local's storage is its frame slot;
// any other base is a reference value, whose referent the opening dereference
// names. Each further dereference reads the reference held in the storage
// reached so far -- or, where that storage is a wrapper, reaches its contents
// for a read -- a member step reaches the storage where the declaration
// declaring that member placed it, a value cell a later step continues into is
// opened through its own access, an element step into a fixed-size unpacked
// array is arithmetic on where the array lies and into any other container
// asks the value reached so far for the element it names, the way the access
// needs it, and a component step lies at an offset in the product, or at the
// union's own start for a member of one.
auto CodeGenFunction::ResolvePlaceAddress(
    const lir::Place& place, PlaceAccess access) -> diag::Result<llvm::Value*> {
  auto step = place.chain.begin();
  llvm::Value* address = nullptr;

  // What a dereference of something of type `reached` at `holder` names. A
  // wrapper's contents are the wrapper's to answer for: read, they are where it
  // keeps them; written, they are reached through the write the wrapper
  // opened, which is what reports it. Anything else is the reference `value`
  // answers with, opened.
  const auto dereferenced =
      [&](lir::TypeId reached, llvm::Value* holder,
          const auto& value) -> diag::Result<llvm::Value*> {
    const std::optional<std::pair<support::LibraryDecl, lir::TypeId>> wrapper =
        WrapperOf(module_->Unit().types.Get(reached));
    if (!wrapper.has_value()) {
      return OpenedReferent(value(), reached);
    }
    switch (access) {
      case PlaceAccess::kRead:
        break;
      case PlaceAccess::kWrite:
        throw InternalError(
            "llvm codegen: a write into what a wrapper holds is made through "
            "the write the wrapper opened -- please report this as a bug");
    }
    auto domain = DomainOf(wrapper->second);
    if (!domain) {
      return std::unexpected(std::move(domain.error()));
    }
    return ContentsOf(*domain, wrapper->first, holder);
  };

  const auto* use = std::get_if<lir::Use>(&place.base);
  if (lir::IsPlaceLocal(*fn_, place.base)) {
    address = values_.at(use->value);
  } else {
    // A value base refers to storage, so opening it is what the base value
    // already answers; the dereference is the step that says the storage is
    // what the place names. A prefix that stops before that step -- the wrapper
    // half of an access whose wrapper is itself a value, as a net driver's
    // handle is -- has no dereference left to consume and names that same
    // storage.
    if (step != place.chain.end() &&
        !std::holds_alternative<lir::DerefProjection>(*step)) {
      throw InternalError(
          "llvm codegen: a place over a value base must open with a "
          "dereference");
    }
    auto base = LowerOperand(place.base);
    if (!base) {
      return std::unexpected(std::move(base.error()));
    }
    const lir::TypeId base_type = OperandType(place.base);
    if (step == place.chain.end()) {
      address = OpenedReferent(*base, base_type);
    } else {
      auto named = dereferenced(
          base_type, *base, [&]() -> llvm::Value* { return *base; });
      if (!named) {
        return std::unexpected(std::move(named.error()));
      }
      address = *named;
      ++step;
    }
  }

  for (; step != place.chain.end(); ++step) {
    // What the chain holds where this step applies, which decides how a
    // dereference reaches what it names: crossing a wrapper or a counted hold
    // is an operation rather than a load.
    const lir::TypeId reached = lir::PlaceTypeBefore(
        module_->Unit(), *fn_, place, std::distance(place.chain.begin(), step));
    auto reached_storage = std::visit(
        Overloaded{
            // Storage holding a reference holds it as an address to load.
            [&](const lir::DerefProjection&) -> diag::Result<llvm::Value*> {
              return dereferenced(reached, address, [&]() -> llvm::Value* {
                return builder_.CreateLoad(module_->Types().Ptr(), address);
              });
            },
            [&](const lir::MemberProjection& projection)
                -> diag::Result<llvm::Value*> {
              return MemberStorage(address, projection.member);
            },
            [&](const lir::ElementProjection& element)
                -> diag::Result<llvm::Value*> {
              auto taken =
                  lowering_.ElementStepOf(reached, element.coordinates, access);
              if (!taken) {
                return std::unexpected(std::move(taken.error()));
              }
              return std::visit(
                  Overloaded{
                      [&](const StepWithinArray& within)
                          -> diag::Result<llvm::Value*> {
                        auto position =
                            LowerOperand(element.coordinates.front());
                        if (!position) {
                          return std::unexpected(std::move(position.error()));
                        }
                        return ArrayElementAddress(
                            reached, address,
                            OperandRef{
                                .value = *position,
                                .type =
                                    OperandType(element.coordinates.front())},
                            within);
                      },
                      [&](const StepByEntry& entry)
                          -> diag::Result<llvm::Value*> {
                        std::vector<LlvmArgAbi> arranged = Addresses(1);
                        std::vector<llvm::Value*> args{address};
                        auto filled = SelectorArgs(
                            element.coordinates, entry.coordinates, arranged,
                            args);
                        if (!filled) {
                          return std::unexpected(std::move(filled.error()));
                        }
                        return CallEntry(
                            entry.entry.symbol, module_->Types().Ptr(),
                            std::move(arranged), args);
                      }},
                  *taken);
            },
            // A component step is taken over a product or a union, whose type
            // lays it out, so its component lies at an offset from it -- every
            // member of a union at none -- whoever holds it.
            [&](const lir::ComponentProjection& component)
                -> diag::Result<llvm::Value*> {
              return ComponentAddress(reached, address, component.index.value);
            },
            [](const lir::SliceProjection&) -> diag::Result<llvm::Value*> {
              throw InternalError(
                  "llvm codegen: bits lie at no address of their own, and are "
                  "read and written by the load or store of their place -- "
                  "please report this as a bug");
            },
            // An element of a machine array lies its index's count of
            // strides past where the array starts, as C subscripts one, a
            // stride being an element's storage rounded up to its alignment.
            [&](const lir::IndexProjection& element)
                -> diag::Result<llvm::Value*> {
              auto index = LowerOperand(element.index);
              if (!index) {
                return std::unexpected(std::move(index.error()));
              }
              const auto& array = module_->Unit()
                                      .types.Get(reached)
                                      .Get<lir::MachineArrayType>();
              const std::size_t stride =
                  value::SequenceLayoutOf(
                      module_->Types().LayoutOf(array.element).layout, 1)
                      .stride;
              return builder_.CreateInBoundsGEP(
                  builder_.getInt8Ty(), address,
                  builder_.CreateMul(
                      builder_.CreateSExtOrTrunc(*index, builder_.getInt64Ty()),
                      builder_.getInt64(stride)));
            }},
        *step);
    if (!reached_storage) {
      return std::unexpected(std::move(reached_storage.error()));
    }
    address = *reached_storage;
    // A value cell is not where the value it holds lies for every value -- a
    // cell of a value too large for a frame holds the address of bytes kept
    // apart -- so a step into the value continues from what the cell's own
    // access hands out.
    const std::ptrdiff_t reached_by =
        std::distance(place.chain.begin(), step) + 1;
    if (reached_by == std::ssize(place.chain)) {
      continue;
    }
    const lir::Place cell_prefix{
        .base = place.base,
        .chain = {place.chain.begin(), place.chain.begin() + reached_by}};
    if (const std::optional<support::ValueDomain> cell =
            lowering_.PlaceValueCellDomain(
                cell_prefix, lir::PlaceTypeBefore(
                                 module_->Unit(), *fn_, place, reached_by))) {
      address = ValueCellContents(*cell, address);
    }
  }
  return address;
}

auto CodeGenFunction::ArrayElementAddress(
    lir::TypeId array_type, llvm::Value* array, const OperandRef& position,
    const StepWithinArray& step) -> diag::Result<llvm::Value*> {
  llvm::Type* const ptr = module_->Types().Ptr();
  llvm::Type* const byte = builder_.getInt8Ty();
  llvm::Type* const word = builder_.getInt64Ty();
  // How many elements there are, stated by the array's type, and where the
  // element at the position `number` lies: that many strides past where the
  // array starts.
  const ArrayLayout& layout = module_->Types().LayoutOfArray(array_type);
  llvm::Value* const count = builder_.getInt64(layout.count);
  const auto lying_at = [&, stride = layout.stride](llvm::Value* number) {
    return builder_.CreateInBoundsGEP(
        byte, array, builder_.CreateMul(number, builder_.getInt64(stride)));
  };
  // A position names an element where none of its bits is unknown and its
  // number, read unsigned so that a negative one is past every count, counts
  // one. A position held as a machine integer has no unknown bit.
  const Planes named =
      module_->Unit()
              .types.Get(position.type)
              .MachineIntegerSignedness()
              .has_value()
          ? Planes{.value = position.value,
                   .unknown =
                       llvm::ConstantInt::get(position.value->getType(), 0)}
          : LoadPosition(position);
  llvm::Value* const known = builder_.CreateIsNull(named.unknown);
  llvm::Value* const counted = builder_.CreateICmpULT(
      builder_.CreateZExtOrTrunc(named.value, builder_.getInt64Ty()), count);
  llvm::Value* const names_one = builder_.CreateAnd(known, counted);

  llvm::Function* const fn = builder_.GetInsertBlock()->getParent();
  llvm::LLVMContext& context = builder_.getContext();
  llvm::BasicBlock* const there =
      llvm::BasicBlock::Create(context, "element", fn);
  llvm::BasicBlock* const nowhere =
      llvm::BasicBlock::Create(context, "no_element", fn);
  llvm::BasicBlock* const joined =
      llvm::BasicBlock::Create(context, "element_reached", fn);
  builder_.CreateCondBr(names_one, there, nowhere);

  builder_.SetInsertPoint(there);
  llvm::Value* const lying =
      lying_at(builder_.CreateZExtOrTrunc(named.value, word));
  builder_.CreateBr(joined);

  builder_.SetInsertPoint(nowhere);
  auto answered = CallNoElement(step.no_element);
  if (!answered) {
    return std::unexpected(std::move(answered.error()));
  }
  builder_.CreateBr(joined);

  builder_.SetInsertPoint(joined);
  llvm::PHINode* const reached = builder_.CreatePHI(ptr, 2);
  reached->addIncoming(lying, there);
  reached->addIncoming(*answered, nowhere);
  return reached;
}

auto CodeGenFunction::CallNoElement(const EntryCall& entry)
    -> diag::Result<llvm::Value*> {
  const LlvmFnAbi abi = AtMachineTypes(
      *module_, entry.abi, ReturnDirect{.type = module_->Types().Ptr()});
  auto args = module_->BuildCallArgs(builder_, abi, {});
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  return builder_.CreateCall(
      module_->RuntimeFunction(entry.symbol, abi), *args);
}

// A member sits where the declaration declaring it placed it, which is the
// same in every value of a declaration extending that one.
auto CodeGenFunction::MemberStorage(
    llvm::Value* owner, const lir::StatedMemberRef& member)
    -> diag::Result<llvm::Value*> {
  auto placed = module_->PlacedMembersOf(member.declared_by);
  if (!placed) {
    return std::unexpected(std::move(placed.error()));
  }
  return builder_.CreateConstInBoundsGEP1_64(
      builder_.getInt8Ty(), owner, (*placed)->offsets.at(member.slot.value));
}

// The address of what `reference` refers to, given the type it is. Most
// references are the address already and opening one is nothing. A counted
// hold on a value carries what it names as a fact it holds rather than is, so
// the runtime answers which storage is meant. A class handle is never opened
// here: one naming no object fails the design (LRM 8.4), so the layer above
// states the opening as a call that can be unwound out of.
auto CodeGenFunction::OpenedReferent(llvm::Value* reference, lir::TypeId type)
    -> llvm::Value* {
  const lir::Type& referring = module_->Unit().types.Get(type);
  if (referring.Is<lir::UnmanagedRefType>()) {
    return HeldAddress(reference);
  }
  if (referring.Is<lir::ManagedRefType>()) {
    throw InternalError(
        "llvm codegen: a class handle is dereferenced by a step, where the "
        "layer above states a call that opens it -- please report this as a "
        "bug");
  }
  const auto* pointer = referring.As<lir::PointerType>();
  if (pointer == nullptr) {
    return reference;
  }
  switch (pointer->ownership) {
    case lir::PointerOwnership::kUnique:
    case lir::PointerOwnership::kBorrowed:
      return reference;
    case lir::PointerOwnership::kShared:
      break;
  }
  llvm::Type* const result = module_->Types().Ptr();
  const std::array<llvm::Value*, 1> args{reference};
  return CallEntry(
      RuntimeSymbol(RuntimeOp::kSharedPointerDeref), result, Addresses(1),
      args);
}

auto CodeGenFunction::AccessGranted(lir::TypeId address_type) const
    -> PlaceAccess {
  const auto* pointer =
      module_->Unit().types.Get(address_type).As<lir::PointerType>();
  if (pointer == nullptr) {
    return PlaceAccess::kWrite;
  }
  switch (pointer->mutability) {
    case support::Mutability::kReadOnly:
      return PlaceAccess::kRead;
    case support::Mutability::kMutable:
      return PlaceAccess::kWrite;
  }
  throw InternalError("llvm codegen: unknown mutability");
}

// Taking the address of a place. What that address is, is the place's own
// answer; what it becomes depends on what is being built. A reference names
// storage that may belong to a subscribable variable or not, and the body
// holding one is lowered once for every caller, so it cannot ask which it was
// lent (LRM 13.5.2) -- which is why the variable is recorded here, where the
// place it came from still answers. Every other address is the address itself.
// Either way what is addressed is the value where it lies, which a value cell
// hands out through its own access. An address granting only reading reaches
// the storage the way a read does, which for a wrapper is where it keeps its
// contents.
auto CodeGenFunction::LowerAddrOf(
    const lir::AddrOfInstr& addr, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  auto address = ResolvePlaceAddress(addr.place, AccessGranted(result_type));
  if (!address) {
    return std::unexpected(std::move(address.error()));
  }
  const lir::TypeId reached_type = lir::PlaceTypeBefore(
      module_->Unit(), *fn_, addr.place, std::ssize(addr.place.chain));
  llvm::Value* storage = *address;
  if (const std::optional<support::ValueDomain> held =
          lowering_.PlaceValueCellDomain(addr.place, reached_type)) {
    storage = ValueCellContents(*held, storage);
  }
  const lir::TypePool& types = module_->Unit().types;
  if (!types.Get(result_type)
           .IsDeclaredBy(support::LibraryDecl::kVariableReference)) {
    return storage;
  }
  if (const lir::Type& reached = types.Get(reached_type);
      reached.IsDeclaredBy(support::LibraryDecl::kCell)) {
    auto domain = DomainOf(*reached.FindValueType());
    if (!domain) {
      return std::unexpected(std::move(domain.error()));
    }
    return BuildInto(
        RuntimeSymbol(*domain, RuntimeOp::kCellRefer), Addresses(1), {storage},
        out);
  }
  return BuildInto(
      RuntimeSymbol(RuntimeOp::kReferStorage), Addresses(1), {storage}, out);
}

auto CodeGenFunction::LowerBinary(
    const lir::BinaryInstr& binary, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  using Lowered = diag::Result<llvm::Value*>;
  auto form = lowering_.OperatorFormOf(binary);
  if (!form) {
    return std::unexpected(std::move(form.error()));
  }
  return std::visit(
      Overloaded{
          // What arrives as a machine integer is the words a synthesized
          // transition computes over, which stand for no value of the design
          // at all.
          [&](const MachineOperator& machine) -> Lowered {
            return LowerMachineBinary(binary, machine.signedness);
          },
          [&](const AddressOffset&) -> Lowered {
            auto address = LowerOperand(binary.lhs);
            if (!address) {
              return std::unexpected(std::move(address.error()));
            }
            auto count = LowerOperand(binary.rhs);
            if (!count) {
              return std::unexpected(std::move(count.error()));
            }
            // The count widens by its own signedness, as clang widens the
            // index of pointer arithmetic (CGExprScalar.cpp,
            // emitPointerArithmetic), and moves by whole values of what the
            // address points at.
            const lir::TypePool& types = module_->Unit().types;
            const lir::TypeId pointee = types.Get(OperandType(binary.lhs))
                                            .Get<lir::PointerType>()
                                            .pointee;
            const auto is_signed = [&] {
              switch (types.Get(OperandType(binary.rhs))
                          .Get<lir::MachineIntType>()
                          .signedness) {
                case lir::Signedness::kSigned:
                  return true;
                case lir::Signedness::kUnsigned:
                  return false;
              }
              throw InternalError("llvm codegen: unknown signedness");
            }();
            llvm::Value* const counted = builder_.CreateIntCast(
                *count, builder_.getInt64Ty(), is_signed);
            llvm::Value* const bytes = builder_.CreateMul(
                counted, builder_.getInt64(
                             module_->Types().LayoutOf(pointee).layout.size));
            auto* const by = [&]() -> llvm::Value* {
              switch (binary.op) {
                case lir::BinaryOp::kAdd:
                  return bytes;
                case lir::BinaryOp::kSub:
                  return builder_.CreateNeg(bytes);
                case lir::BinaryOp::kMul:
                case lir::BinaryOp::kDiv:
                case lir::BinaryOp::kMod:
                case lir::BinaryOp::kBitwiseAnd:
                case lir::BinaryOp::kBitwiseOr:
                case lir::BinaryOp::kBitwiseXor:
                case lir::BinaryOp::kEquality:
                case lir::BinaryOp::kInequality:
                case lir::BinaryOp::kLessThan:
                case lir::BinaryOp::kLessEqual:
                case lir::BinaryOp::kGreaterThan:
                case lir::BinaryOp::kGreaterEqual:
                case lir::BinaryOp::kLogicalAnd:
                case lir::BinaryOp::kLogicalOr:
                case lir::BinaryOp::kShl:
                case lir::BinaryOp::kShr:
                  break;
              }
              throw InternalError(
                  "llvm codegen: an address moved by an operator other than "
                  "+ or -");
            }();
            return builder_.CreateInBoundsGEP(
                builder_.getInt8Ty(), *address, by);
          },
          [&](const IdentityOperator&) -> Lowered {
            return LowerIdentityComparison(binary, result_type, out);
          },
          [&](const RealOperator&) -> Lowered {
            return LowerRealBinary(binary, result_type, out);
          },
          [&](const IntegralOperator&) -> Lowered {
            auto lhs = LowerOperand(binary.lhs);
            if (!lhs) {
              return std::unexpected(std::move(lhs.error()));
            }
            auto rhs = LowerOperand(binary.rhs);
            if (!rhs) {
              return std::unexpected(std::move(rhs.error()));
            }
            const std::array<OperandRef, 2> operands{
                OperandRef{.value = *lhs, .type = OperandType(binary.lhs)},
                OperandRef{.value = *rhs, .type = OperandType(binary.rhs)}};
            return LowerIntegral(
                IntegralOpOf(binary.op), operands, result_type, out);
          },
          [&](const EntryCall& entry) -> Lowered {
            return LowerEntryBinary(binary, entry, result_type, out);
          }},
      *form);
}

auto CodeGenFunction::LowerEntryBinary(
    const lir::BinaryInstr& binary, const EntryCall& entry,
    lir::TypeId result_type, llvm::Value* out) -> diag::Result<llvm::Value*> {
  auto lhs = LowerOperand(binary.lhs);
  if (!lhs) {
    return std::unexpected(std::move(lhs.error()));
  }
  auto rhs = LowerOperand(binary.rhs);
  if (!rhs) {
    return std::unexpected(std::move(rhs.error()));
  }
  const std::array<llvm::Value*, 2> values{*lhs, *rhs};
  const auto call = [&](ReturnInfo ret) -> diag::Result<llvm::CallInst*> {
    const LlvmFnAbi abi = AtMachineTypes(*module_, entry.abi, ret);
    auto args = module_->BuildCallArgs(builder_, abi, values);
    if (!args) {
      return std::unexpected(std::move(args.error()));
    }
    if (std::holds_alternative<ReturnIndirect>(ret)) {
      args->push_back(out);
    }
    return builder_.CreateCall(
        module_->RuntimeFunction(entry.symbol, abi), *args);
  };
  switch (lir::BinaryAnswerOf(binary.op)) {
    case lir::BinaryAnswer::kOperandType: {
      auto called = call(ReturnIndirect{.returned = module_->Types().Ptr()});
      if (!called) {
        return std::unexpected(std::move(called.error()));
      }
      return out;
    }
    // The entry answers the scalar, which is held here as a value of the type
    // the instruction states.
    case lir::BinaryAnswer::kOneBit: {
      const std::optional<value::IntegralShape> answer =
          module_->Types().IntegralShapeOf(result_type);
      if (!answer.has_value()) {
        throw InternalError(
            "llvm codegen: a comparison is stated at no integral type -- "
            "please report this as a bug");
      }
      auto called = call(ReturnDirect{.type = builder_.getInt8Ty()});
      if (!called) {
        return std::unexpected(std::move(called.error()));
      }
      StoreComparisonAnswer(builder_, *called, out, *answer);
      return out;
    }
  }
  throw InternalError("llvm codegen: unknown binary answer");
}

auto CodeGenFunction::LowerMachineBinary(
    const lir::BinaryInstr& binary, lir::Signedness signedness)
    -> diag::Result<llvm::Value*> {
  auto lhs = LowerOperand(binary.lhs);
  if (!lhs) {
    return std::unexpected(std::move(lhs.error()));
  }
  auto rhs = LowerOperand(binary.rhs);
  if (!rhs) {
    return std::unexpected(std::move(rhs.error()));
  }
  // The operand's own signedness is what division, remainder and the ordering
  // comparisons need. A logical operator over machine values would have to
  // decide whether its second operand runs, which a selection states instead,
  // so none arrives here.
  const bool is_signed = signedness == lir::Signedness::kSigned;
  switch (binary.op) {
    case lir::BinaryOp::kAdd:
      return builder_.CreateAdd(*lhs, *rhs);
    case lir::BinaryOp::kSub:
      return builder_.CreateSub(*lhs, *rhs);
    case lir::BinaryOp::kMul:
      return builder_.CreateMul(*lhs, *rhs);
    case lir::BinaryOp::kDiv:
      return is_signed ? builder_.CreateSDiv(*lhs, *rhs)
                       : builder_.CreateUDiv(*lhs, *rhs);
    case lir::BinaryOp::kMod:
      return is_signed ? builder_.CreateSRem(*lhs, *rhs)
                       : builder_.CreateURem(*lhs, *rhs);
    case lir::BinaryOp::kBitwiseAnd:
      return builder_.CreateAnd(*lhs, *rhs);
    case lir::BinaryOp::kBitwiseOr:
      return builder_.CreateOr(*lhs, *rhs);
    case lir::BinaryOp::kLogicalAnd:
    case lir::BinaryOp::kLogicalOr:
      throw InternalError(
          "llvm codegen: a logical operator over machine values; a condition "
          "search is a selection");
    case lir::BinaryOp::kBitwiseXor:
      return builder_.CreateXor(*lhs, *rhs);
    case lir::BinaryOp::kShl:
      return builder_.CreateShl(*lhs, *rhs);
    case lir::BinaryOp::kShr:
      return is_signed ? builder_.CreateAShr(*lhs, *rhs)
                       : builder_.CreateLShr(*lhs, *rhs);
    case lir::BinaryOp::kEquality:
      return builder_.CreateICmpEQ(*lhs, *rhs);
    case lir::BinaryOp::kInequality:
      return builder_.CreateICmpNE(*lhs, *rhs);
    case lir::BinaryOp::kLessThan:
      return is_signed ? builder_.CreateICmpSLT(*lhs, *rhs)
                       : builder_.CreateICmpULT(*lhs, *rhs);
    case lir::BinaryOp::kLessEqual:
      return is_signed ? builder_.CreateICmpSLE(*lhs, *rhs)
                       : builder_.CreateICmpULE(*lhs, *rhs);
    case lir::BinaryOp::kGreaterThan:
      return is_signed ? builder_.CreateICmpSGT(*lhs, *rhs)
                       : builder_.CreateICmpUGT(*lhs, *rhs);
    case lir::BinaryOp::kGreaterEqual:
      return is_signed ? builder_.CreateICmpSGE(*lhs, *rhs)
                       : builder_.CreateICmpUGE(*lhs, *rhs);
  }
  throw InternalError("llvm codegen: unknown binary operator");
}

// Two references owning nothing are equal where they hold one address (LRM
// 6.14, 25.9), which is the machine comparison of the two addresses, answered
// as the one-bit value of the design the instruction states.
auto CodeGenFunction::LowerIdentityComparison(
    const lir::BinaryInstr& binary, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  auto lhs = LowerOperand(binary.lhs);
  if (!lhs) {
    return std::unexpected(std::move(lhs.error()));
  }
  auto rhs = LowerOperand(binary.rhs);
  if (!rhs) {
    return std::unexpected(std::move(rhs.error()));
  }
  llvm::Value* const left = HeldAddress(*lhs);
  llvm::Value* const right = HeldAddress(*rhs);
  llvm::Value* same = nullptr;
  switch (binary.op) {
    case lir::BinaryOp::kEquality:
      same = builder_.CreateICmpEQ(left, right);
      break;
    case lir::BinaryOp::kInequality:
      same = builder_.CreateICmpNE(left, right);
      break;
    case lir::BinaryOp::kAdd:
    case lir::BinaryOp::kSub:
    case lir::BinaryOp::kMul:
    case lir::BinaryOp::kDiv:
    case lir::BinaryOp::kMod:
    case lir::BinaryOp::kBitwiseAnd:
    case lir::BinaryOp::kBitwiseOr:
    case lir::BinaryOp::kBitwiseXor:
    case lir::BinaryOp::kLessThan:
    case lir::BinaryOp::kLessEqual:
    case lir::BinaryOp::kGreaterThan:
    case lir::BinaryOp::kGreaterEqual:
    case lir::BinaryOp::kLogicalAnd:
    case lir::BinaryOp::kLogicalOr:
    case lir::BinaryOp::kShl:
    case lir::BinaryOp::kShr:
      throw InternalError(
          "llvm codegen: a reference owning nothing has only its equality "
          "operators (LRM 6.14) -- please report this as a bug");
  }
  return StoreComparison(same, result_type, out);
}

auto CodeGenFunction::StoreComparison(
    llvm::Value* holds, lir::TypeId result_type, llvm::Value* out)
    -> llvm::Value* {
  StoreComparisonAnswer(
      builder_, builder_.CreateZExt(holds, builder_.getInt8Ty()), out,
      module_->Types().RequiredIntegralShapeOf(result_type));
  return out;
}

auto CodeGenFunction::HeldAddress(llvm::Value* reference) -> llvm::Value* {
  return builder_.CreateLoad(module_->Types().Ptr(), reference);
}

// LRM 6.12 makes a real the IEEE 754 value of its width, so its arithmetic and
// its comparisons are the IEEE ones, each the one instruction that computes it.
// None carries a fast-math flag, and none may: such a flag lets the optimizer
// assume no operand is a NaN or an infinity, reassociate a sum, or fuse a
// product into the sum that reads it, and each of those changes a result the
// standard fixes. An ordered comparison is false where either operand is a NaN
// and the unordered inequality true, as LRM 11.4.5 compares two reals as
// values.
auto CodeGenFunction::LowerRealBinary(
    const lir::BinaryInstr& binary, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  auto lhs = LowerOperand(binary.lhs);
  if (!lhs) {
    return std::unexpected(std::move(lhs.error()));
  }
  auto rhs = LowerOperand(binary.rhs);
  if (!rhs) {
    return std::unexpected(std::move(rhs.error()));
  }
  const lir::TypeId operand_type = OperandType(binary.lhs);
  llvm::Value* const left = HeldFloat(*lhs, operand_type);
  llvm::Value* const right = HeldFloat(*rhs, operand_type);
  const auto computed = [&](llvm::Value* value) -> llvm::Value* {
    builder_.CreateStore(value, out);
    return out;
  };
  const auto compared = [&](llvm::Value* holds) -> llvm::Value* {
    return StoreComparison(holds, result_type, out);
  };
  switch (binary.op) {
    case lir::BinaryOp::kAdd:
      return computed(builder_.CreateFAdd(left, right));
    case lir::BinaryOp::kSub:
      return computed(builder_.CreateFSub(left, right));
    case lir::BinaryOp::kMul:
      return computed(builder_.CreateFMul(left, right));
    case lir::BinaryOp::kDiv:
      return computed(builder_.CreateFDiv(left, right));
    case lir::BinaryOp::kEquality:
      return compared(builder_.CreateFCmpOEQ(left, right));
    case lir::BinaryOp::kInequality:
      return compared(builder_.CreateFCmpUNE(left, right));
    case lir::BinaryOp::kLessThan:
      return compared(builder_.CreateFCmpOLT(left, right));
    case lir::BinaryOp::kLessEqual:
      return compared(builder_.CreateFCmpOLE(left, right));
    case lir::BinaryOp::kGreaterThan:
      return compared(builder_.CreateFCmpOGT(left, right));
    case lir::BinaryOp::kGreaterEqual:
      return compared(builder_.CreateFCmpOGE(left, right));
    case lir::BinaryOp::kMod:
    case lir::BinaryOp::kBitwiseAnd:
    case lir::BinaryOp::kBitwiseOr:
    case lir::BinaryOp::kBitwiseXor:
    case lir::BinaryOp::kShl:
    case lir::BinaryOp::kShr:
      throw InternalError(
          "llvm codegen: an operator LRM 11.3.1 gives no real operand -- "
          "please report this as a bug");
    // A logical operator reads its operands' truths, which a real reaches it
    // reduced to (LRM 11.4.7).
    case lir::BinaryOp::kLogicalAnd:
    case lir::BinaryOp::kLogicalOr:
      throw InternalError(
          "llvm codegen: a logical operator is handed a real rather than its "
          "truth -- please report this as a bug");
  }
  throw InternalError("llvm codegen: unknown binary operator");
}

auto CodeGenFunction::HeldFloat(llvm::Value* real, lir::TypeId type)
    -> llvm::Value* {
  return builder_.CreateLoad(FloatOf(type), real);
}

auto CodeGenFunction::FloatOf(lir::TypeId type) -> llvm::Type* {
  switch (module_->Unit().types.Get(type).Get<lir::RealType>().width) {
    case support::FloatWidth::k32:
      return builder_.getFloatTy();
    case support::FloatWidth::k64:
      return builder_.getDoubleTy();
  }
  throw InternalError("llvm codegen: unknown real width");
}

auto CodeGenFunction::LowerUnary(
    const lir::UnaryInstr& unary, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  const lir::TypeId operand_type = OperandType(unary.operand);
  // A machine integer's operator is the machine instruction over one scalar.
  // This is how the reduced predicate a real's or a reference's `!` produces
  // is negated before it is widened back to a one-bit integral value.
  if (module_->Unit()
          .types.Get(operand_type)
          .MachineIntegerSignedness()
          .has_value()) {
    return LowerMachineUnary(unary);
  }
  auto operand = LowerOperand(unary.operand);
  if (!operand) {
    return std::unexpected(std::move(operand.error()));
  }
  if (module_->Types().IntegralShapeOf(operand_type).has_value()) {
    const std::array<OperandRef, 1> operands{
        OperandRef{.value = *operand, .type = operand_type}};
    return LowerIntegral(IntegralOpOf(unary.op), operands, result_type, out);
  }
  // A real's negation is the IEEE one (LRM 6.12), which flips the sign of a
  // zero and of a NaN as well; its `!` is reduced to a predicate before it
  // arrives here.
  if (module_->Unit().types.Get(operand_type).Is<lir::RealType>() &&
      unary.op == lir::UnaryOp::kMinus) {
    builder_.CreateStore(
        builder_.CreateFNeg(HeldFloat(*operand, operand_type)), out);
    return out;
  }
  throw InternalError(
      "llvm codegen: a unary operator over a value no instruction computes -- "
      "please report this as a bug");
}

auto CodeGenFunction::LowerMachineUnary(const lir::UnaryInstr& unary)
    -> diag::Result<llvm::Value*> {
  auto operand = LowerOperand(unary.operand);
  if (!operand) {
    return std::unexpected(std::move(operand.error()));
  }
  // Signedness decides none of these: negation and complement are one
  // instruction whichever way the sign bit is read.
  llvm::Value* const zero = llvm::ConstantInt::get((*operand)->getType(), 0);
  switch (unary.op) {
    case lir::UnaryOp::kLogicalNot:
      return builder_.CreateICmpEQ(*operand, zero);
    case lir::UnaryOp::kMinus:
      return builder_.CreateSub(zero, *operand);
    case lir::UnaryOp::kBitwiseNot:
      return builder_.CreateNot(*operand);
  }
  throw InternalError("llvm codegen: unknown unary operator");
}

// A cast says only which type a value is read as, so the pair of types is the
// whole of what it states and the machine conversion follows from that pair.
// Two types mapping to one machine type convert by nothing at all; a machine
// boolean is what the value's own domain answers about it; and between two
// machine integers the value resizes, repeating the sign bit only when the
// *source* is signed, the destination's signedness saying how the result is
// later read rather than what the added high bits hold. MIR's verification
// admits no other pair.
auto CodeGenFunction::LowerCast(
    const lir::CastInstr& cast, lir::TypeId result_type)
    -> diag::Result<llvm::Value*> {
  auto operand = LowerOperand(cast.operand);
  if (!operand) {
    return std::unexpected(std::move(operand.error()));
  }
  const lir::TypeId operand_type = OperandType(cast.operand);
  // Every part of an object starts where the object does, so a pointer to or
  // a handle of one class read as one of another, or as the part every object
  // starts with, is the same address and the same handle.
  // One integral type read as another is the same bytes only where the two
  // lay a value out alike, which is what a cast between them states; a
  // difference in width or in states is a conversion, which is an operation.
  const std::optional<value::IntegralShape> read_from =
      module_->Types().IntegralShapeOf(operand_type);
  const std::optional<value::IntegralShape> read_as =
      module_->Types().IntegralShapeOf(result_type);
  if (read_from.has_value() && read_as.has_value() &&
      (read_from->width != read_as->width ||
       read_from->domain != read_as->domain)) {
    throw InternalError(
        "llvm codegen: a cast between integral types laid out differently -- "
        "please report this as a bug");
  }
  // A reference owning nothing is held where the address it is lies, so it is
  // read as that address and made by putting one there; whether it is true is
  // whether the address is null (LRM 6.14).
  const lir::TypePool& types = module_->Unit().types;
  if (types.Get(operand_type).Is<lir::UnmanagedRefType>() &&
      !types.Get(result_type).Is<lir::UnmanagedRefType>()) {
    llvm::Value* const held = HeldAddress(*operand);
    if (types.Get(result_type).Is<lir::MachineBoolType>()) {
      return builder_.CreateIsNotNull(held);
    }
    return held;
  }
  if (types.Get(result_type).Is<lir::UnmanagedRefType>() &&
      !types.Get(operand_type).Is<lir::UnmanagedRefType>()) {
    llvm::Value* const storage = StorageFor(result_type);
    builder_.CreateStore(*operand, storage);
    return storage;
  }
  // A real is held where the IEEE value it is lies (LRM 6.12), so it is read
  // as the machine float of its width and made by putting one there; whether
  // it is true is whether it differs from zero, which a NaN does (LRM 12.4).
  if (types.Get(operand_type).Is<lir::RealType>()) {
    llvm::Value* const held = HeldFloat(*operand, operand_type);
    if (types.Get(result_type).Is<lir::MachineBoolType>()) {
      return builder_.CreateFCmpUNE(
          held, llvm::ConstantFP::getZero(held->getType()));
    }
    return held;
  }
  if (types.Get(result_type).Is<lir::RealType>()) {
    llvm::Value* const storage = StorageFor(result_type);
    builder_.CreateStore(*operand, storage);
    return storage;
  }
  llvm::Type* target = module_->Types().Map(result_type);
  if ((*operand)->getType() == target) {
    return *operand;
  }
  if (module_->Unit().types.Get(result_type).Is<lir::MachineBoolType>()) {
    // Reducing a machine integer to a predicate is a machine comparison
    // against zero. What arrives this way is a runtime entry's plain answer,
    // which stands for no value of the design and so belongs to no domain that
    // could name an entry.
    if (module_->Unit().types.Get(operand_type).MachineIntegerSignedness()) {
      return builder_.CreateICmpNE(
          *operand, llvm::ConstantInt::get((*operand)->getType(), 0));
    }
    if (read_from.has_value()) {
      const std::array<OperandRef, 1> operands{
          OperandRef{.value = *operand, .type = operand_type}};
      return LowerIntegral(
          support::IntegralOp::kIsTrue, operands, result_type, nullptr);
    }
    auto domain = DomainOf(operand_type);
    if (!domain) {
      return std::unexpected(std::move(domain.error()));
    }
    const std::array<llvm::Value*, 1> args{*operand};
    return CallEntry(
        RuntimeSymbol(*domain, RuntimeOp::kToBool), target, Addresses(1), args);
  }
  const std::optional<lir::Signedness> signedness =
      module_->Unit().types.Get(operand_type).MachineIntegerSignedness();
  if (!signedness) {
    throw InternalError(
        "llvm codegen: a cast between types no cast joins -- please report "
        "this as a bug");
  }
  return builder_.CreateIntCast(
      *operand, target, *signedness == lir::Signedness::kSigned);
}

auto CodeGenFunction::BodyAt(llvm::Value* table, std::uint64_t slot)
    -> llvm::Value* {
  llvm::Type* ptr_ty = module_->Types().Ptr();
  return builder_.CreateLoad(
      ptr_ty, builder_.CreateConstInBoundsGEP1_64(ptr_ty, table, slot));
}

auto CodeGenFunction::LandingPadFor(lir::BlockId target) -> llvm::BasicBlock* {
  llvm::BasicBlock*& pad = landing_pads_[target.value];
  if (pad == nullptr) {
    pad = MakeLandingPad(ends_in_taking_[target.value], [&] {
      builder_.CreateBr(blocks_[target.value]);
    });
  }
  return pad;
}

auto CodeGenFunction::MakeLandingPad(
    bool catches, llvm::function_ref<void()> continue_at) -> llvm::BasicBlock* {
  // The referee is named on the function rather than at the landing, so it is
  // set the first time one is needed and is absent from a body that has none.
  if (!value_->hasPersonalityFn()) {
    value_->setPersonalityFn(
        llvm::cast<llvm::Constant>(
            module_->Module()
                .getOrInsertFunction(
                    "__gxx_personality_v0",
                    llvm::FunctionType::get(builder_.getInt32Ty(), true))
                .getCallee()));
  }
  const llvm::IRBuilderBase::InsertPointGuard resumed(builder_);
  llvm::BasicBlock* const block =
      llvm::BasicBlock::Create(module_->Context(), "landing", value_);
  builder_.SetInsertPoint(block);
  // A frame that takes the raise matches anything, naming no raised type:
  // which region claims a departure is a question about the target it names,
  // which is asked once the runtime has said what arrived.
  llvm::LandingPadInst* const landing =
      builder_.CreateLandingPad(LandingPadType(), 1);
  if (catches) {
    landing->addClause(llvm::ConstantPointerNull::get(module_->Types().Ptr()));
  } else {
    landing->setCleanup(true);
  }
  builder_.CreateStore(
      builder_.CreateExtractValue(landing, 0), ExceptionSlot());
  continue_at();
  return block;
}

auto CodeGenFunction::BlocksEndingInTaking() const -> std::vector<bool> {
  // By each block's position, the positions of the blocks reached only by
  // unwinding that go on to it.
  const std::size_t count = fn_->blocks.size();
  std::vector<std::vector<std::size_t>> reached_from(count);
  std::vector<bool> ends(count, false);
  std::vector<std::size_t> pending;
  for (std::size_t at = 0; at < count; ++at) {
    const lir::BasicBlock& block = fn_->blocks[at];
    if (!block.is_cleanup) {
      continue;
    }
    if (std::holds_alternative<lir::ReceiveDepartureTerm>(
            block.terminator.data)) {
      ends[at] = true;
      pending.push_back(at);
    }
    for (const lir::BlockId next : lir::SuccessorsOf(block.terminator.data)) {
      reached_from[next.value].push_back(at);
    }
  }
  while (!pending.empty()) {
    const std::size_t at = pending.back();
    pending.pop_back();
    for (const std::size_t from : reached_from[at]) {
      if (!ends[from]) {
        ends[from] = true;
        pending.push_back(from);
      }
    }
  }
  return ends;
}

auto CodeGenFunction::ExceptionSlot() -> llvm::Value* {
  if (exception_slot_ != nullptr) {
    return exception_slot_;
  }
  exception_slot_ = FrameStorage(module_->Types().Ptr());
  // The slot lasts the whole body, so nothing ends it; a coroutine's slot
  // states its start as every slot of one does, or the split asks of every
  // pair of the landings writing it whether a suspension lies between them.
  if (IsCoroutine()) {
    llvm::BasicBlock* const body = blocks_.front();
    llvm::IRBuilder<> at(body, body->getFirstInsertionPt());
    at.CreateLifetimeStart(exception_slot_);
  }
  return exception_slot_;
}

auto CodeGenFunction::LowerInvoke(
    const lir::CallInstr& call, const DestinationRef& destination,
    llvm::BasicBlock* normal, llvm::BasicBlock* unwind)
    -> diag::Result<llvm::Value*> {
  invoke_dest_ = InvokeDest{.normal = normal, .unwind = unwind};
  auto answered = LowerCall(call, destination);
  invoke_dest_.reset();
  if (answered && !builder_.GetInsertBlock()->hasTerminator()) {
    builder_.CreateBr(normal);
  }
  return answered;
}

auto CodeGenFunction::LowerReceiveDepartureInto(
    const lir::ReceiveDepartureTerm& taken) -> diag::Result<void> {
  auto destination = ResolveDestination(taken.departure);
  if (!destination) {
    return std::unexpected(std::move(destination.error()));
  }
  BeginCatch(builder_.CreateLoad(module_->Types().Ptr(), ExceptionSlot()));
  llvm::BasicBlock* const received =
      llvm::BasicBlock::Create(module_->Context(), "received", value_);
  // What leaves the asking is not the design's, or the raise the asking makes:
  // the catch ends on its way, and it goes on as the same raise.
  llvm::BasicBlock* const declined =
      MakeLandingPad(ends_in_taking_[taken.otherwise.value], [&] {
        EndCatch();
        builder_.CreateBr(blocks_[taken.otherwise.value]);
      });
  auto answered = LowerInvoke(
      lir::ReceiveDepartureCall(), *destination, received, declined);
  if (!answered) {
    return std::unexpected(std::move(answered.error()));
  }
  builder_.SetInsertPoint(received);
  EndCatch();
  StoreInto(*destination, *answered, builder_);
  builder_.CreateBr(blocks_[taken.then.value]);
  return {};
}

void CodeGenFunction::ResumeUnwinding() {
  // A coroutine unwound out of is done, and says so before the unwinding
  // leaves it, as LLVM's coroutines ask of a landing pad. Its body starts at
  // its initial suspension, so nothing unwinds while it is first entered and
  // no frame is left to free here.
  if (IsCoroutine()) {
    builder_.CreateCall(
        llvm::Intrinsic::getOrInsertDeclaration(
            &module_->Module(), llvm::Intrinsic::coro_end),
        {llvm::ConstantPointerNull::get(module_->Types().Ptr()),
         builder_.getInt1(true),
         llvm::ConstantTokenNone::get(module_->Context())});
  }
  builder_.CreateResume(builder_.CreateInsertValue(
      llvm::PoisonValue::get(LandingPadType()),
      builder_.CreateLoad(module_->Types().Ptr(), ExceptionSlot()), 0));
}

void CodeGenFunction::BeginCatch(llvm::Value* exception) {
  llvm::PointerType* const ptr = module_->Types().Ptr();
  llvm::CallInst* const call = builder_.CreateCall(
      module_->Module().getOrInsertFunction(
          "__cxa_begin_catch", llvm::FunctionType::get(ptr, {ptr}, false)),
      {exception});
  call->setDoesNotThrow();
}

void CodeGenFunction::EndCatch() {
  llvm::CallInst* const call =
      builder_.CreateCall(module_->Module().getOrInsertFunction(
          "__cxa_end_catch",
          llvm::FunctionType::get(builder_.getVoidTy(), false)));
  call->setDoesNotThrow();
}

auto CodeGenFunction::LandingPadType() -> llvm::StructType* {
  llvm::PointerType* const exception = module_->Types().Ptr();
  llvm::IntegerType* const selector = builder_.getInt32Ty();
  return llvm::StructType::get(exception, selector);
}

auto CodeGenFunction::ResolveCall(
    const lir::CallInstr& call, lir::TypeId result_type,
    llvm::function_ref<llvm::Value*()> return_slot)
    -> diag::Result<ResolvedCall> {
  std::vector<llvm::Value*> operands;
  operands.reserve(call.args.size());
  for (const lir::Operand& arg : call.args) {
    auto lowered = LowerOperand(arg);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    operands.push_back(*lowered);
  }
  auto abi = arranger_.LlvmFnAbiOf(call, result_type);
  if (!abi) {
    return std::unexpected(std::move(abi.error()));
  }
  auto args = module_->BuildCallArgs(builder_, *abi, operands);
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  // Storage for what the callee builds goes last, whichever kind of callee it
  // is: an entry of the library and a body of this program take it alike.
  llvm::Value* const slot = std::visit(
      Overloaded{
          [](const ReturnDirect&) -> llvm::Value* { return nullptr; },
          [&](const ReturnIndirect&) { return return_slot(); }},
      abi->ret);
  if (slot != nullptr) {
    args->push_back(slot);
  }
  auto callee = ResolveCallee(call, result_type, *abi, *args);
  if (!callee) {
    return std::unexpected(std::move(callee.error()));
  }
  return ResolvedCall{
      .callee = *callee, .args = *std::move(args), .return_slot = slot};
}

auto CodeGenFunction::LowerOperandRefs(std::span<const lir::Operand> operands)
    -> diag::Result<std::vector<OperandRef>> {
  std::vector<OperandRef> lowered;
  lowered.reserve(operands.size());
  for (const lir::Operand& operand : operands) {
    auto value = LowerOperand(operand);
    if (!value) {
      return std::unexpected(std::move(value.error()));
    }
    lowered.push_back(
        OperandRef{.value = *value, .type = OperandType(operand)});
  }
  return lowered;
}

auto CodeGenFunction::LowerIntegralCall(
    support::IntegralOp op, const lir::BuiltinTarget& target,
    const lir::CallInstr& call, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  auto operands = LowerOperandRefs(call.args);
  if (!operands) {
    return std::unexpected(std::move(operands.error()));
  }
  // An operation generic over the type it answers at is called at that type,
  // and any other answers at the type its operands settle, which the call has.
  if (!support::RuntimeEntryOf(target.fn).takes_a_type_argument) {
    return LowerIntegral(op, *operands, result_type, out);
  }
  if (!target.type_argument.has_value()) {
    throw InternalError(
        "llvm codegen: an entry generic over the type it answers at is "
        "called at none -- please report this as a bug");
  }
  return LowerIntegral(op, *operands, *target.type_argument, out);
}

auto CodeGenFunction::EmitCallOrInvoke(
    llvm::FunctionCallee callee, std::span<llvm::Value* const> args)
    -> llvm::Value* {
  if (invoke_dest_.has_value()) {
    return builder_.CreateInvoke(
        callee, invoke_dest_->normal, invoke_dest_->unwind, args);
  }
  return builder_.CreateCall(callee, args);
}

auto CodeGenFunction::LowerAwaitResume(
    const lir::CallInstr& call, lir::TypeId result_type)
    -> diag::Result<llvm::Value*> {
  auto execution = LowerOperand(call.args.at(0));
  if (!execution) {
    return std::unexpected(std::move(execution.error()));
  }
  // Where the value lies is a fact of the awaited frame's layout, asked of it
  // as `handle.promise()` is, so it is known before the call that may raise
  // instead.
  llvm::Value* answer = nullptr;
  if (const std::optional<lir::TypeId> answered =
          module_->Unit().types.Get(result_type).Pointee()) {
    const value::ProductLayout promise =
        module_->Types().PromiseLayoutOf(answered);
    llvm::Value* const at = builder_.CreateCall(
        llvm::Intrinsic::getOrInsertDeclaration(
            &module_->Module(), llvm::Intrinsic::coro_promise),
        {*execution,
         builder_.getInt32(static_cast<std::uint32_t>(promise.whole.align)),
         builder_.getInt1(false)});
    answer = builder_.CreateConstInBoundsGEP1_64(
        builder_.getInt8Ty(), at, promise.offsets.back());
  }
  const std::array<llvm::Value*, 1> args{*execution};
  llvm::Value* const resumed = EmitCallOrInvoke(
      module_->RuntimeFunction(
          RuntimeSymbol(lir::CoroutineTarget::Op::kAwaitResume),
          CallArranger::Arrange(
              Addresses(1), ReturnDirect{.type = builder_.getVoidTy()})),
      args);
  return answer != nullptr ? answer : resumed;
}

auto CodeGenFunction::LowerCall(
    const lir::CallInstr& call, const DestinationRef& destination)
    -> diag::Result<llvm::Value*> {
  using Lowered = diag::Result<llvm::Value*>;
  return std::visit(
      Overloaded{
          [&](const OrdinaryCall&) {
            return LowerOrdinaryCall(call, destination);
          },
          [&](const ForwardedOperand&) {
            return LowerOperand(call.args.at(0));
          },
          [&](const GenerationElementAddress&) -> Lowered {
            auto data = LowerOperand(call.args.at(1));
            if (!data) {
              return std::unexpected(std::move(data.error()));
            }
            auto index = LowerOperand(call.args.at(2));
            if (!index) {
              return std::unexpected(std::move(index.error()));
            }
            const lir::TypePool& types = module_->Unit().types;
            const lir::TypeId array =
                types.Get(OperandType(call.args.at(0))).Pointee().value();
            const std::uint64_t size =
                module_->Types()
                    .LayoutOf(*types.Get(array).ContainerElementType())
                    .layout.size;
            return builder_.CreateInBoundsGEP(
                builder_.getInt8Ty(), *data,
                builder_.CreateMul(
                    builder_.CreateZExtOrTrunc(*index, builder_.getInt64Ty()),
                    builder_.getInt64(size)));
          },
          [&](const NoElementAnswer& answer) -> Lowered {
            return CallNoElement(answer.entry);
          },
          [&](const TypeRecordAddress& record) -> Lowered {
            auto address = module_->ValueTypeRecord(record.type);
            if (!address) {
              return std::unexpected(std::move(address.error()));
            }
            return *address;
          },
          [&](const TypeSize& size) -> Lowered {
            return builder_.getInt64(
                module_->Types().LayoutOf(size.type).layout.size);
          },
          [&](const TypeAlignment& alignment) -> Lowered {
            return builder_.getInt64(
                module_->Types().LayoutOf(alignment.type).layout.align);
          }},
      lowering_.CallFormOf(call, TypeOf(destination)));
}

auto CodeGenFunction::LowerOrdinaryCall(
    const lir::CallInstr& call, const DestinationRef& destination)
    -> diag::Result<llvm::Value*> {
  using Lowered = diag::Result<llvm::Value*>;
  const lir::TypeId result_type = TypeOf(destination);
  // The call made on what the target names.
  const auto called = [&](const auto&) -> Lowered {
    auto resolved = ResolveCall(call, result_type, [&] {
      return std::visit(
          Overloaded{
              // A transient answered in storage is given storage of its own,
              // as rustc gives an operand local storage for an indirect
              // return.
              [&](const PendingOperand&) {
                return EnsureDestination(destination);
              },
              [](const PlaceRef& place) { return place.address; }},
          destination);
    });
    if (!resolved) {
      return std::unexpected(std::move(resolved.error()));
    }
    llvm::Value* const answered =
        EmitCallOrInvoke(resolved->callee, resolved->args);
    return resolved->return_slot != nullptr ? resolved->return_slot : answered;
  };
  return std::visit(
      Overloaded{
          // An operation over integral values is the instructions it is on
          // planes, or a call on the library's entry.
          [&](const lir::BuiltinTarget& builtin) -> Lowered {
            const std::optional<support::IntegralOp> integral =
                support::RuntimeEntryOf(builtin.fn).integral;
            if (!integral.has_value()) {
              return called(builtin);
            }
            return LowerIntegralCall(
                *integral, builtin, call, result_type,
                EnsureDestination(destination));
          },
          // Ending a value, copying one and moving one are steps of its life,
          // which its type says how to carry out.
          [&](const lir::EndValueTarget&) -> Lowered {
            auto ended = LowerOperand(call.args.at(0));
            if (!ended) {
              return std::unexpected(std::move(ended.error()));
            }
            auto end = EndValue(OperandType(call.args.at(0)), *ended);
            if (!end) {
              return std::unexpected(std::move(end.error()));
            }
            return nullptr;
          },
          [&](const lir::CopyValueTarget&) -> Lowered {
            llvm::Value* const out = EnsureDestination(destination);
            if (FilledWithZeros(call.args.at(0), result_type, out)) {
              return out;
            }
            auto copied = LowerOperand(call.args.at(0));
            if (!copied) {
              return std::unexpected(std::move(copied.error()));
            }
            return CopyValue(result_type, *copied, out);
          },
          [&](const lir::RelocateValueTarget&) -> Lowered {
            llvm::Value* const out = EnsureDestination(destination);
            if (FilledWithZeros(call.args.at(0), result_type, out)) {
              return out;
            }
            auto relocated = LowerOperand(call.args.at(0));
            if (!relocated) {
              return std::unexpected(std::move(relocated.error()));
            }
            return RelocateValue(result_type, *relocated, out);
          },
          [&](const lir::OpenWriteTarget& t) { return called(t); },
          [&](const lir::CoroutineTarget& t) -> Lowered {
            switch (t.op) {
              case lir::CoroutineTarget::Op::kAwaitSuspend:
              case lir::CoroutineTarget::Op::kPark:
                return called(t);
              case lir::CoroutineTarget::Op::kAwaitResume:
                return LowerAwaitResume(call, result_type);
            }
            throw InternalError("llvm codegen: unknown coroutine operation");
          },
          [&](const lir::FunctionTarget& t) { return called(t); },
          [&](const lir::IndirectTarget& t) { return called(t); },
          [&](const lir::DispatchTarget& t) { return called(t); },
          [&](const lir::InterfaceDispatchTarget& t) { return called(t); },
          [&](const lir::ConstructTarget& t) { return called(t); },
          // Storage of dynamic duration comes from the host's allocation
          // function and goes back to its sized deallocation function, each
          // told the size of a complete object of what the storage holds, as
          // a C++ new-expression asks them.
          [&](const lir::DynamicStorageTarget& storage) -> Lowered {
            switch (storage.op) {
              case lir::DynamicStorageTarget::Op::kAllocate: {
                auto layout = module_->AllocationLayoutOf(
                    *module_->Unit().types.Get(result_type).Pointee());
                if (!layout) {
                  return std::unexpected(std::move(layout.error()));
                }
                const llvm::FunctionCallee allocate = module_->OperatorNew();
                return builder_.CreateCall(
                    allocate, {builder_.getInt64(layout->size)});
              }
              case lir::DynamicStorageTarget::Op::kDeallocate: {
                auto given = LowerOperand(call.args.at(0));
                if (!given) {
                  return std::unexpected(std::move(given.error()));
                }
                auto deleted = module_->EmitDeleteCall(
                    builder_,
                    *module_->Unit()
                         .types.Get(OperandType(call.args.at(0)))
                         .Pointee(),
                    *given);
                if (!deleted) {
                  return std::unexpected(std::move(deleted.error()));
                }
                return nullptr;
              }
            }
            throw InternalError(
                "llvm codegen: unknown dynamic-storage operation");
          },
          [&](const lir::BuildCellTarget&) -> Lowered {
            auto storage = LowerOperand(call.args.at(0));
            if (!storage) {
              return std::unexpected(std::move(storage.error()));
            }
            auto built = module_->BuildCell(
                builder_,
                *module_->Unit()
                     .types.Get(OperandType(call.args.at(0)))
                     .Pointee(),
                *storage);
            if (!built) {
              return std::unexpected(std::move(built.error()));
            }
            return nullptr;
          },
          [&](const lir::CreationTarget& t) { return called(t); },
          [&](const lir::SymbolTarget& t) { return called(t); },
          [&](const lir::ForeignTarget& t) { return called(t); },
          [&](const lir::ControlEffectTarget& t) { return called(t); }},
      call.target);
}

auto CodeGenFunction::LowerBitsParts(std::span<const lir::Projection> slices)
    -> diag::Result<std::vector<BitsPartRef>> {
  std::vector<BitsPartRef> lowered;
  lowered.reserve(slices.size());
  for (const lir::Projection& step : slices) {
    const auto& slice = std::get<lir::SliceProjection>(step);
    // A part's start is a position, which is what the layer above states
    // every ordinal as.
    const lir::TypeId start_type = OperandType(slice.start);
    const std::optional<value::IntegralShape> stated =
        module_->Types().IntegralShapeOf(start_type);
    if (!stated.has_value() || *stated != value::kShapeOf<value::Position>) {
      throw InternalError(
          "llvm codegen: a part of an integral value starts at something "
          "that is not stated as a position -- please report this as a bug");
    }
    auto start = LowerOperand(slice.start);
    if (!start) {
      return std::unexpected(std::move(start.error()));
    }
    lowered.push_back(
        BitsPartRef{
            .start = OperandRef{.value = *start, .type = start_type},
            .type = slice.part});
  }
  return lowered;
}

auto CodeGenFunction::OuterBitRuns(std::span<const BitsPartRef> parts)
    -> llvm::Value* {
  llvm::Type* const count = builder_.getInt64Ty();
  llvm::StructType* const crossing = module_->Types().BitRunType();
  auto* const all = llvm::ArrayType::get(crossing, parts.size());
  llvm::Value* const storage = FrameStorage(all);
  for (std::size_t i = 0; i < parts.size(); ++i) {
    const BitsPartRef& part = parts[i];
    llvm::Value* const slot =
        builder_.CreateConstInBoundsGEP2_64(all, storage, 0, i);
    builder_.CreateStore(
        part.start.value, builder_.CreateStructGEP(crossing, slot, 0));
    llvm::Value* const width = llvm::ConstantInt::get(
        count, module_->Types().RequiredIntegralShapeOf(part.type).width);
    builder_.CreateStore(width, builder_.CreateStructGEP(crossing, slot, 1));
  }
  return ViewOver(storage, parts.size());
}

auto CodeGenFunction::LoadBits(
    const lir::Place& place, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  const std::size_t kept = place.chain.size() - SlicesEnding(place);
  const lir::Place holding = PrefixOf(place, kept);
  const lir::TypeId whole = lir::PlaceTypeBefore(
      module_->Unit(), *fn_, place, std::ssize(holding.chain));
  // Where the value the bits lie in lies, read where it is.
  auto at = LoadPlace(holding, whole);
  if (!at) {
    return std::unexpected(std::move(at.error()));
  }
  auto parts = LowerBitsParts(std::span(place.chain).subspan(kept));
  if (!parts) {
    return std::unexpected(std::move(parts.error()));
  }
  if (ReadBitsInPlace(*at, whole, *parts, result_type, out)) {
    return out;
  }
  // Bits past what a frame keeps are read by one call, which crosses every
  // part but the last in a span and the last as where the bits start.
  const EntryCall entry =
      lowering_.BitsLoadCallOf(whole, parts->back().start.type, result_type);
  const LlvmFnAbi abi = AtMachineTypes(
      *module_, entry.abi, ReturnDirect{.type = module_->Types().Void()});
  const std::array<llvm::Value*, 4> operands{
      *at, OuterBitRuns(std::span(*parts).first(parts->size() - 1)),
      parts->back().start.value, out};
  auto args = module_->BuildCallArgs(builder_, abi, operands);
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  builder_.CreateCall(module_->RuntimeFunction(entry.symbol, abi), *args);
  return out;
}

auto CodeGenFunction::StoreBits(const lir::StoreInstr& store)
    -> diag::Result<llvm::Value*> {
  const lir::Place& place = store.place;
  const std::size_t kept = place.chain.size() - SlicesEnding(place);
  const lir::Place holding = PrefixOf(place, kept);
  const lir::TypeId whole = lir::PlaceTypeBefore(
      module_->Unit(), *fn_, place, std::ssize(holding.chain));
  auto parts = LowerBitsParts(std::span(place.chain).subspan(kept));
  if (!parts) {
    return std::unexpected(std::move(parts.error()));
  }
  auto written = LowerOperand(store.value);
  if (!written) {
    return std::unexpected(std::move(written.error()));
  }
  const lir::TypeId written_type = OperandType(store.value);
  // Bits of the value a write in progress designates are written by one call
  // on the designation, which hears which bits moved: every part but the one
  // written crosses in the span, and the one written as where the bits start.
  const lir::TypeId base_type = OperandType(place.base);
  if (const lir::Type& designated = module_->Unit().types.Get(base_type);
      designated.DereferenceReaches() ==
      support::DereferenceReaches::kLanding) {
    auto designation = LowerOperand(place.base);
    if (!designation) {
      return std::unexpected(std::move(designation.error()));
    }
    auto entry = lowering_.DesignatedBitsCallOf(
        base_type, *designated.FindValueType(), parts->back().start.type,
        written_type);
    if (!entry) {
      return std::unexpected(std::move(entry.error()));
    }
    const LlvmFnAbi abi = AtMachineTypes(
        *module_, entry->abi, ReturnDirect{.type = module_->Types().Void()});
    const std::array<llvm::Value*, 4> operands{
        *designation, OuterBitRuns(std::span(*parts).first(parts->size() - 1)),
        parts->back().start.value, *written};
    auto args = module_->BuildCallArgs(builder_, abi, operands);
    if (!args) {
      return std::unexpected(std::move(args.error()));
    }
    return builder_.CreateCall(
        module_->RuntimeFunction(entry->symbol, abi), *args);
  }
  // Anywhere else the bits are written where the value lies.
  auto address = ResolvePlaceAddress(holding, PlaceAccess::kWrite);
  if (!address) {
    return std::unexpected(std::move(address.error()));
  }
  llvm::Value* at = *address;
  if (const std::optional<support::ValueDomain> held =
          lowering_.PlaceValueCellDomain(holding, whole)) {
    at = ValueCellContents(*held, at);
  }
  if (StoreBitsInPlace(
          at, whole, *parts,
          OperandRef{.value = *written, .type = written_type})) {
    return nullptr;
  }
  const EntryCall entry =
      lowering_.BitsStoreCallOf(whole, parts->back().start.type, written_type);
  const LlvmFnAbi abi = AtMachineTypes(
      *module_, entry.abi, ReturnDirect{.type = module_->Types().Void()});
  const std::array<llvm::Value*, 4> operands{
      at, OuterBitRuns(std::span(*parts).first(parts->size() - 1)),
      parts->back().start.value, *written};
  auto args = module_->BuildCallArgs(builder_, abi, operands);
  if (!args) {
    return std::unexpected(std::move(args.error()));
  }
  return builder_.CreateCall(
      module_->RuntimeFunction(entry.symbol, abi), *args);
}

// Every call is a symbol invoked with arguments; the target kinds differ only
// in how the symbol is resolved. A callee this module does not define is
// declared at the type the call's arrangement has.
auto CodeGenFunction::ResolveCallee(
    const lir::CallInstr& call, lir::TypeId result_type, const LlvmFnAbi& abi,
    std::span<llvm::Value* const> args) -> diag::Result<llvm::FunctionCallee> {
  return std::visit(
      Overloaded{
          [&](const lir::BuiltinTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            auto entry = lowering_.EntryOf(t, call, result_type);
            if (!entry) {
              return std::unexpected(std::move(entry.error()));
            }
            return module_->RuntimeFunction(entry->symbol, abi);
          },
          [&](const lir::FunctionTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            return module_->UnitFunction(t.function);
          },
          [&](const lir::IndirectTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            auto callee = LowerOperand(t.callee);
            if (!callee) {
              return std::unexpected(std::move(callee.error()));
            }
            return llvm::FunctionCallee(
                module_->Types().GetFunctionType(abi), *callee);
          },
          // The value holds its class's definition, the definition holds its
          // table, and the table holds the body answering the behavior where
          // the class introducing it put it (LRM 8.20).
          [&](const lir::DispatchTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            if (args.empty()) {
              throw InternalError(
                  "llvm codegen: a dispatched call states no value to dispatch "
                  "on");
            }
            llvm::Type* ptr_ty = module_->Types().Ptr();
            llvm::Value* definition = builder_.CreateLoad(ptr_ty, args[0]);
            llvm::Value* table = builder_.CreateLoad(
                ptr_ty, builder_.CreateConstInBoundsGEP1_64(
                            builder_.getInt8Ty(), definition,
                            runtime::DefinitionLayoutOf().methods));
            llvm::FunctionType* const signature =
                module_->Types().GetFunctionType(abi);
            llvm::Value* const body =
                BodyAt(table, module_->DispatchSlotOf(t.method));
            return llvm::FunctionCallee(signature, body);
          },
          // The table the value's class gives the interface is found
          // among those its definition lists (LRM 8.26.5), and holds the body
          // answering the method where the interface declares it.
          [&](const lir::InterfaceDispatchTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            if (args.empty()) {
              throw InternalError(
                  "llvm codegen: a dispatched call states no value to dispatch "
                  "on");
            }
            auto iface = module_->DefinitionOf(t.requirement.introduced_by);
            if (!iface) {
              return std::unexpected(std::move(iface.error()));
            }
            const std::array<llvm::Value*, 2> found{args[0], *iface};
            llvm::Type* const result = module_->Types().Ptr();
            llvm::Value* table = CallEntry(
                RuntimeSymbol(RuntimeOp::kInterfaceTable), result, Addresses(2),
                found);
            llvm::FunctionType* const signature =
                module_->Types().GetFunctionType(abi);
            llvm::Value* const body =
                BodyAt(table, t.requirement.ordinal.value);
            return llvm::FunctionCallee(signature, body);
          },
          [&](const lir::ConstructTarget&)
              -> diag::Result<llvm::FunctionCallee> {
            auto constructor = lowering_.ConstructorOf(call, result_type);
            if (!constructor) {
              return std::unexpected(std::move(constructor.error()));
            }
            return module_->RuntimeFunction(*constructor, abi);
          },
          [&](const lir::CreationTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            return module_->RuntimeFunction(
                module_->CreationSymbol(t.cls), abi);
          },
          // A body another artifact defines is declared here and resolved by
          // the host, and its operands are this program's own values.
          [&](const lir::SymbolTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            return module_->RuntimeFunction(t.symbol, abi);
          },
          // A foreign symbol is declared, never defined: the host resolves it.
          // The call's operands and result are already the C representations
          // the foreign side declared (LRM 35.5.6, Annex H.7), so what crosses
          // is what the entry takes.
          [&](const lir::ForeignTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            return module_->RuntimeFunction(t.symbol, abi);
          },
          [&](const lir::OpenWriteTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            auto domain = DomainOf(t.value);
            if (!domain) {
              return std::unexpected(std::move(domain.error()));
            }
            return module_->RuntimeFunction(RuntimeSymbol(*domain, t.op), abi);
          },
          [&](const lir::EndValueTarget&)
              -> diag::Result<llvm::FunctionCallee> {
            throw InternalError(
                "llvm codegen: ending a value is emitted where the call is "
                "lowered, and names no callee -- please report this as a bug");
          },
          [&](const lir::CopyValueTarget&)
              -> diag::Result<llvm::FunctionCallee> {
            throw InternalError(
                "llvm codegen: copying a value is emitted where the call is "
                "lowered, and names no callee -- please report this as a bug");
          },
          [&](const lir::RelocateValueTarget&)
              -> diag::Result<llvm::FunctionCallee> {
            throw InternalError(
                "llvm codegen: relocating a value is emitted where the call is "
                "lowered, and names no callee -- please report this as a bug");
          },
          [&](const lir::DynamicStorageTarget&)
              -> diag::Result<llvm::FunctionCallee> {
            throw InternalError(
                "llvm codegen: storage of dynamic duration is allocated or "
                "given back where the call is lowered, and names no callee -- "
                "please report this as a bug");
          },
          [&](const lir::BuildCellTarget&)
              -> diag::Result<llvm::FunctionCallee> {
            throw InternalError(
                "llvm codegen: a cell is built where the call is lowered, and "
                "names no callee -- please report this as a bug");
          },
          [&](const lir::ControlEffectTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            return module_->RuntimeFunction(RuntimeSymbol(t.op), abi);
          },
          [&](const lir::CoroutineTarget& t)
              -> diag::Result<llvm::FunctionCallee> {
            return module_->RuntimeFunction(RuntimeSymbol(t.op), abi);
          }},
      call.target);
}

auto CodeGenFunction::ViewOver(llvm::Value* storage, std::uint64_t count)
    -> llvm::Value* {
  llvm::Value* span = llvm::UndefValue::get(module_->Types().Span());
  span = builder_.CreateInsertValue(span, storage, {0});
  return builder_.CreateInsertValue(
      span,
      llvm::ConstantInt::get(llvm::Type::getInt64Ty(module_->Context()), count),
      {1});
}

// The values are built where the sequence is kept: in the frame for one the
// body holds as a transient, and in the storage that holds it otherwise -- a
// box made for a sequence too large for a frame.
auto CodeGenFunction::LowerArray(
    const lir::ArrayInstr& array, const DestinationRef& destination)
    -> diag::Result<llvm::Value*> {
  const lir::TypeId element_type = module_->Unit()
                                       .types.Get(TypeOf(destination))
                                       .Get<lir::MachineArrayType>()
                                       .element;
  llvm::ArrayType* const storage_ty = llvm::ArrayType::get(
      module_->Types().Map(element_type), array.elements.size());
  llvm::Value* const storage = std::visit(
      Overloaded{
          [&](const PendingOperand&) { return FrameStorage(storage_ty); },
          [&](const PlaceRef& place) { return place.address; }},
      destination);
  for (std::size_t i = 0; i < array.elements.size(); ++i) {
    auto element = LowerOperand(array.elements[i]);
    if (!element) {
      return std::unexpected(std::move(element.error()));
    }
    builder_.CreateStore(
        *element,
        builder_.CreateConstInBoundsGEP2_64(storage_ty, storage, 0, i));
  }
  return ViewOver(storage, array.elements.size());
}

auto CodeGenFunction::LowerAggregate(
    const lir::AggregateInstr& built, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  if (std::optional<lir::Constant> data =
          AggregateAsData(module_->Unit(), result_type, built.parts)) {
    const support::ObjectLayout storage =
        module_->Types().LayoutOf(result_type);
    const llvm::Align align(storage.layout.align);
    builder_.CreateMemCpy(
        out, align, module_->CreateUnnamedGlobalFrom(result_type, *data), align,
        storage.layout.size);
    return out;
  }
  const FieldsShape fields = module_->Types().FieldsOf(result_type);
  for (std::size_t i = 0; i < built.parts.size(); ++i) {
    auto part = BuildPartInto(
        PartTypeAt(fields, i), built.parts[i],
        ComponentAddress(result_type, out, i));
    if (!part) {
      return std::unexpected(std::move(part.error()));
    }
  }
  return out;
}

auto CodeGenFunction::SelectorArgs(
    std::span<const lir::Operand> operands, std::span<const PassMode> modes,
    std::vector<LlvmArgAbi>& arranged, std::vector<llvm::Value*>& args)
    -> diag::Result<void> {
  for (std::size_t i = 0; i < operands.size(); ++i) {
    auto lowered = LowerOperand(operands[i]);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    arranged.push_back(
        LlvmArgAbi{
            .type = module_->Types().Map(OperandType(operands[i])),
            .mode = modes[i]});
    auto crossed = module_->BuildCallArg(builder_, modes[i], *lowered, args);
    if (!crossed) {
      return std::unexpected(std::move(crossed.error()));
    }
  }
  return {};
}

auto CodeGenFunction::LowerTaggedUnion(
    const lir::TaggedUnionInstr& built, lir::TypeId result_type,
    llvm::Value* out) -> diag::Result<llvm::Value*> {
  const TaggedUnionFields& layout =
      module_->Types().LayoutOfTaggedUnion(result_type);
  SetDiscriminant(layout, out, built.member);
  auto made =
      BuildPartInto(layout.members[built.member.value], built.value, out);
  if (!made) {
    return std::unexpected(std::move(made.error()));
  }
  return out;
}

auto CodeGenFunction::LowerSetDiscriminant(const lir::SetDiscriminantInstr& set)
    -> diag::Result<llvm::Value*> {
  auto address = ResolvePlaceAddress(set.place, PlaceAccess::kWrite);
  if (!address) {
    return std::unexpected(std::move(address.error()));
  }
  SetDiscriminant(
      module_->Types().LayoutOfTaggedUnion(
          lir::PlaceType(module_->Unit(), *fn_, set.place)),
      *address, set.member);
  return nullptr;
}

// The tag lies after every member, so the member made in the storage
// afterwards leaves it as it is.
void CodeGenFunction::SetDiscriminant(
    const TaggedUnionFields& layout, llvm::Value* out,
    base::ComponentIndex member) {
  builder_.CreateMemSet(
      out, builder_.getInt8(0), layout.storage.layout.size,
      llvm::Align(layout.storage.layout.align));
  builder_.CreateStore(
      builder_.getIntN(8 * layout.tag.bytes, member.value),
      builder_.CreateConstInBoundsGEP1_64(
          builder_.getInt8Ty(), out, layout.tag.offset));
}

auto CodeGenFunction::LowerDiscriminant(
    const lir::DiscriminantInstr& read, lir::TypeId result_type)
    -> diag::Result<llvm::Value*> {
  const lir::TypeId tagged = lir::PlaceType(module_->Unit(), *fn_, read.place);
  // The union is read where it lies, which a load of a value laid out by its
  // type answers with.
  auto address = LoadPlace(read.place, tagged);
  if (!address) {
    return std::unexpected(std::move(address.error()));
  }
  const value::TagPlacement placed = module_->Types().TagOf(tagged);
  llvm::IntegerType* const tag_type = builder_.getIntNTy(8 * placed.bytes);
  llvm::Value* const tag = builder_.CreateLoad(
      tag_type, builder_.CreateConstInBoundsGEP1_64(
                    builder_.getInt8Ty(), *address, placed.offset));
  return builder_.CreateZExt(tag, module_->Types().Map(result_type));
}

auto CodeGenFunction::LowerOperand(const lir::Operand& operand)
    -> diag::Result<llvm::Value*> {
  return std::visit(
      Overloaded{
          [&](const lir::Use& use) -> diag::Result<llvm::Value*> {
            return values_.at(use.value);
          },
          [&](const lir::IntConst& c) -> diag::Result<llvm::Value*> {
            return LowerIntConst(c);
          },
          [&](const lir::StrConst& c) -> diag::Result<llvm::Value*> {
            return LowerStrConst(c);
          },
          [&](const lir::FloatConst& c) -> diag::Result<llvm::Value*> {
            return LowerFloatConst(c);
          },
          [&](const lir::NullConst& c) -> diag::Result<llvm::Value*> {
            return LowerNullConst(c);
          },
          [&](const lir::BoolConst& c) -> diag::Result<llvm::Value*> {
            return llvm::ConstantInt::get(
                llvm::Type::getInt1Ty(module_->Context()),
                static_cast<std::uint64_t>(c.value));
          },
          // The void value has no bits, so nothing stands for it.
          [](const lir::VoidConst&) -> diag::Result<llvm::Value*> {
            return nullptr;
          },
          // A type's size or alignment is a number of its layout, which this
          // layer lays the type out to answer.
          [&](const lir::LayoutConst& c) -> diag::Result<llvm::Value*> {
            auto layout = module_->AllocationLayoutOf(c.of);
            if (!layout) {
              return std::unexpected(std::move(layout.error()));
            }
            const auto measured = [&]() -> std::uint64_t {
              switch (c.measure) {
                case lir::LayoutConst::Measure::kSize:
                  return layout->size;
                case lir::LayoutConst::Measure::kAlignment:
                  return layout->align;
              }
              throw InternalError("llvm_backend: unknown layout measure");
            };
            return llvm::ConstantInt::get(
                llvm::Type::getInt64Ty(module_->Context()), measured());
          },
          // A constant's bytes are data of the module, and a value of a type
          // held where its bytes lie is that data's address.
          [&](const lir::ConstantRef& c) -> diag::Result<llvm::Value*> {
            return module_->GetAddrOfConstant(c.constant);
          },
          // An address is what it names, wherever it stands.
          [&](const lir::AddressConst& c) -> diag::Result<llvm::Value*> {
            return module_->AddressOf(c.to);
          },
          // The promise is the storage the frame was identified by as it
          // began, where a C++ compiler lays a coroutine's promise out.
          [&](const lir::PromiseAddress&) -> diag::Result<llvm::Value*> {
            if (coro_promise_ == nullptr) {
              throw InternalError(
                  "llvm codegen: a body not entered as a coroutine named its "
                  "promise -- please report this as a bug");
            }
            return coro_promise_;
          }},
      operand);
}

// A machine integer's constant is a native LLVM constant. A constant of an
// integral type of the design is data the unit states, reached by reference.
auto CodeGenFunction::LowerIntConst(const lir::IntConst& constant)
    -> diag::Result<llvm::Value*> {
  const auto* machine =
      module_->Unit().types.Get(constant.type).As<lir::MachineIntType>();
  if (machine == nullptr) {
    return Unsupported(
        "a constant of type '{}' is not yet supported with '--backend llvm'",
        module_->Unit().types.Get(constant.type).KindName());
  }
  return llvm::ConstantInt::get(
      llvm::cast<llvm::IntegerType>(module_->Types().Map(constant.type)),
      constant.value.value_words.front(),
      machine->signedness == lir::Signedness::kSigned);
}

// A string literal materializes as its native constant bytes; the owning
// runtime String is built from them by a constructor, not at the use site.
auto CodeGenFunction::LowerStrConst(const lir::StrConst& constant)
    -> llvm::Value* {
  return builder_.CreateGlobalString(constant.value);
}

// A machine float's constant is a native LLVM constant. A real is held where
// the IEEE value it is lies (LRM 6.12), so its constant is that float put
// there, as a real is made from any float.
auto CodeGenFunction::LowerFloatConst(const lir::FloatConst& constant)
    -> llvm::Value* {
  const lir::Type& type = module_->Unit().types.Get(constant.type);
  if (type.Is<lir::MachineFloatType>()) {
    return llvm::ConstantFP::get(
        module_->Types().Map(constant.type), constant.value);
  }
  llvm::Value* const storage = StorageFor(constant.type);
  builder_.CreateStore(
      llvm::ConstantFP::get(FloatOf(constant.type), constant.value), storage);
  return storage;
}

auto CodeGenFunction::LowerNullConst(const lir::NullConst& constant)
    -> llvm::Value* {
  // Referring to nothing is a value of the type like any other, so where the
  // type's values are objects the null one is too, built in the frame like any
  // other, and where they are an address held where it lies the null one is
  // the null address held there. It holds nothing, so its storage going away
  // is the whole of its end. A pointer has no object behind it to build, so
  // there the null is the null pointer itself.
  if (module_->Unit().types.Get(constant.type).Is<lir::UnmanagedRefType>()) {
    llvm::Value* const storage = StorageFor(constant.type);
    builder_.CreateStore(
        llvm::ConstantPointerNull::get(module_->Types().Ptr()), storage);
    return storage;
  }
  const std::optional<support::ValueDomain> domain =
      ValueDomainOf(module_->Unit(), constant.type);
  if (domain.has_value()) {
    return BuildInto(
        RuntimeSymbol(*domain, RuntimeOp::kDefault), {}, {},
        ObjectStorage(*domain));
  }
  return llvm::ConstantPointerNull::get(
      llvm::cast<llvm::PointerType>(module_->Types().Map(constant.type)));
}

// A capture is a member of the closure value, built where the closure lays it
// out, copied or moved as LIR says the closure takes it.
auto CodeGenFunction::LowerClosure(
    const lir::ClosureInstr& built, lir::TypeId result_type, llvm::Value* out)
    -> diag::Result<llvm::Value*> {
  auto definition = module_->DefinitionOf(result_type);
  if (!definition) {
    return std::unexpected(std::move(definition.error()));
  }
  auto placed = module_->PlacedMembersOf(result_type);
  if (!placed) {
    return std::unexpected(std::move(placed.error()));
  }
  // The closure is made in `out`, where its value lies: the library's part
  // at its start is the address of its definition, stored as a constructor
  // stores a class's table address, and its captures lie after it.
  builder_.CreateStore(*definition, out);
  for (std::size_t i = 0; i < built.captures.size(); ++i) {
    auto made = BuildPartInto(
        (*placed)->types.at(i), built.captures[i],
        builder_.CreateConstInBoundsGEP1_64(
            builder_.getInt8Ty(), out, (*placed)->offsets.at(i)));
    if (!made) {
      return std::unexpected(std::move(made.error()));
    }
  }
  return out;
}

}  // namespace lyra::backend::llvm_backend
