#include "lyra/lir/verify.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/lir/place_query.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::lir {

namespace {

// What the storage at a place holds, for a place a reference is taken over:
// the value a variable's cell or a net holds, which a reference over either
// names, or, for storage nothing wraps, the storage itself.
auto LentValues(const CompilationUnit& unit, TypeId storage) -> TypeId {
  const Type& type = unit.types.Get(storage);
  if (type.LentAsItsValue()) {
    return *type.FindValueType();
  }
  return storage;
}

// A place reached through a write in progress -- bits of the value it
// designates -- is the target of a store and of nothing else: the store is a
// call on the designation, which hears which bits move, and nothing lies there
// to read or to take the address of. A local holding a designation is stored,
// loaded and addressed as that designation, which reaches nothing through it.
void RequireDesignatedBitsOnlyStored(
    const CompilationUnit& unit, const Function& fn, const Place& place,
    bool stored) {
  if (!unit.types.Get(OperandType(fn, place.base)).DereferencesToLanding() ||
      place.chain.empty()) {
    return;
  }
  const bool bits_through_it =
      place.chain.size() > 1 &&
      std::holds_alternative<DerefProjection>(place.chain.front()) &&
      std::ranges::all_of(
          place.chain | std::views::drop(1), [](const Projection& step) {
            return std::holds_alternative<SliceProjection>(step);
          });
  if (!stored || !bits_through_it) {
    throw InternalError(
        "lir verify: a place reached through a write in progress is other "
        "than bits of its value stored through it");
  }
}

// A step selecting bits is taken within an integral value, starts at a value
// of an integral type and is stated at an integral type, and only another such
// step follows it, since bits have no parts but bits.
void RequireSlicesWellFormed(
    const CompilationUnit& unit, const Function& fn, const Place& place) {
  const auto is_integral = [&](TypeId type) {
    return unit.types.Get(type).Is<IntegralType>();
  };
  bool within_bits = false;
  for (std::size_t at = 0; at < place.chain.size(); ++at) {
    const auto* slice = std::get_if<SliceProjection>(&place.chain[at]);
    if (slice == nullptr) {
      if (within_bits) {
        throw InternalError(
            "lir verify: a step other than one selecting bits follows bits");
      }
      continue;
    }
    within_bits = true;
    if (!is_integral(PlaceTypeBefore(
            unit, fn, place, static_cast<std::ptrdiff_t>(at))) ||
        !is_integral(slice->part) ||
        !is_integral(OperandType(fn, slice->start))) {
      throw InternalError(
          "lir verify: bits are selected within a value, stated at a type, or "
          "started at a value that is not integral");
    }
  }
}

// Whether `argument` meets `parameter`, the parameter at `position`. A body of
// a class entering what a class it derives from declares hands its own object,
// whose class is another type (LRM 8.13), so a receiver is met by an address of
// the same kind of any object, as MIR leaves a receiver out of what a call
// meets.
auto MeetsParameter(
    const TypePool& types, std::size_t position, TypeId argument,
    TypeId parameter) -> bool {
  if (argument == parameter) {
    return true;
  }
  const auto* handed = types.Get(argument).As<PointerType>();
  const auto* taken = types.Get(parameter).As<PointerType>();
  return position == 0 && handed != nullptr && taken != nullptr &&
         handed->ownership == taken->ownership &&
         types.Get(handed->pointee).Is<ObjectType>() &&
         types.Get(taken->pointee).Is<ObjectType>();
}

// A call of a function of this unit states what that function takes and
// answers. Below this layer two references are one machine address, so nothing
// later can tell a call of the wrong type from a call of the right one.
void RequireCallMeetsFunction(
    const CompilationUnit& unit, const Function& caller, FunctionId called,
    std::span<const Operand> args, TypeId result_type) {
  const TypePool& types = unit.types;
  const std::string& name = unit.functions.Declaration(called).name;
  const Function& callee = unit.functions.Get(called);
  if (args.size() != callee.arg_count) {
    throw InternalError(
        std::format(
            "lir verify: a call of '{}' states {} arguments where it takes {}",
            name, args.size(), callee.arg_count));
  }
  for (std::size_t i = 0; i < args.size(); ++i) {
    const TypeId argument = OperandType(caller, args[i]);
    const TypeId parameter = callee.locals.Get(callee.Arg(i)).type;
    if (!MeetsParameter(types, i, argument, parameter)) {
      throw InternalError(
          std::format(
              "lir verify: argument {} of a call of '{}' is of another type "
              "than its parameter ({} [{}], parameter {} [{}])",
              i, name, types.Get(argument).KindName(), argument.value,
              types.Get(parameter).KindName(), parameter.value));
    }
  }
  if (result_type != callee.result_type) {
    throw InternalError(
        std::format(
            "lir verify: a call of '{}' takes its answer at another type than "
            "it answers",
            name));
  }
}

// What a call's target requires of the operands the call states and of the
// answer it takes.
void RequireCallWellFormed(
    const CompilationUnit& unit, const Function& fn, const CallTarget& target,
    std::span<const Operand> args, TypeId result_type) {
  if (const auto* called = std::get_if<FunctionTarget>(&target)) {
    RequireCallMeetsFunction(unit, fn, called->function, args, result_type);
  }
}

// Whether a call of `target` answers storage holding no value yet: the heap's,
// what an allocation function of the library hands out, or where the reserved
// placement form is told to place one.
auto AllocatesStorage(const CallTarget& target) -> bool {
  if (const auto* storage = std::get_if<DynamicStorageTarget>(&target)) {
    switch (storage->op) {
      case DynamicStorageTarget::Op::kAllocate:
        return true;
      case DynamicStorageTarget::Op::kDeallocate:
        return false;
    }
    throw InternalError("lir verify: unknown dynamic-storage operation");
  }
  if (const auto* entry = std::get_if<BuiltinTarget>(&target)) {
    return support::HandsOutStorage(
        support::RuntimeEntryOf(entry->fn).declaration);
  }
  return false;
}

// The values that name storage of dynamic duration just allocated, by local
// id: storage holding no value yet, as a frame slot is before its first. An
// allocation stated as an invoke defines its value the same way.
auto AllocatedStorage(const Function& fn) -> std::vector<bool> {
  std::vector<bool> allocated(fn.locals.size(), false);
  const auto record = [&](const Destination& destination,
                          const CallTarget& target) {
    const auto* defined = std::get_if<Transient>(&destination);
    if (defined != nullptr && AllocatesStorage(target)) {
      allocated.at(defined->value.value) = true;
    }
  };
  for (const BasicBlock& block : fn.blocks) {
    for (const Instr& instr : block.instrs) {
      const auto* assign = std::get_if<AssignInstr>(&instr.data);
      const auto* call =
          assign != nullptr ? std::get_if<CallInstr>(&assign->value) : nullptr;
      if (call != nullptr) {
        record(assign->destination, call->target);
      }
    }
    if (const auto* invoke = std::get_if<InvokeTerm>(&block.terminator.data)) {
      record(invoke->destination, invoke->call.target);
    }
  }
  return allocated;
}

// Whether `place` is storage holding no value until it is initialized: a frame
// slot, the body's return place, which holds nothing until the body makes its
// answer there, or what storage just allocated holds -- or a part of any of
// them, which holds nothing until the value being built there makes it, part
// by part as clang builds an initializer list into its destination. A part of
// any other storage lies in a value that storage holds. This admits the shapes
// a construction takes but does not prove each part is made exactly once,
// which no check here tracks.
auto HoldsNothingYet(
    const CompilationUnit& unit, const Function& fn,
    const std::vector<bool>& allocated, const Place& place) -> bool {
  const auto* base = std::get_if<Use>(&place.base);
  if (base == nullptr) {
    return false;
  }
  std::ptrdiff_t first = 0;
  if (allocated.at(base->value.value) && !place.chain.empty() &&
      std::holds_alternative<DerefProjection>(place.chain.front())) {
    first = 1;
  } else if (!IsPlaceLocal(fn, place.base) && fn.return_place != base->value) {
    return false;
  }
  const auto steps = std::views::iota(first, std::ranges::ssize(place.chain));
  return std::ranges::all_of(steps, [&](std::ptrdiff_t at) {
    return std::visit(
        Overloaded{
            [](const ComponentProjection&) { return true; },
            [](const ElementProjection&) { return true; },
            // What a view is of is somebody else's storage.
            [&](const IndexProjection&) {
              return !unit.types.Get(PlaceTypeBefore(unit, fn, place, at))
                          .Is<MachineSpanType>();
            },
            // A member step that opens nothing is a capture of the closure
            // being built.
            [](const MemberProjection&) { return true; },
            // Storage reached through what the value holds is somebody
            // else's, which holds a value of its own.
            [](const DerefProjection&) { return false; },
            // Bits are written into the value already there.
            [](const SliceProjection&) { return false; }},
        place.chain[static_cast<std::size_t>(at)]);
  });
}

// A value is put into storage only where it is made, and only into storage
// holding nothing yet that can hold one, which it initializes; whether what
// puts it there makes one is `makes_value`.
void RequireInitializes(
    const CompilationUnit& unit, const Function& fn,
    const std::vector<bool>& allocated, const Destination& destination,
    bool makes_value) {
  std::visit(
      Overloaded{
          [](const Transient&) {},
          [&](const Place& place) {
            if (!makes_value || !HoldsNothingYet(unit, fn, allocated, place)) {
              const auto* base = std::get_if<Use>(&place.base);
              throw InternalError(
                  std::format(
                      "lir verify: a value is put into storage where nothing "
                      "is made, or where the storage already holds one (into "
                      "{}{})",
                      base != nullptr ? std::format("%{}", base->value.value)
                                      : std::string("storage no value names"),
                      place.chain.empty() ? "" : " through a projection"));
            }
            if (unit.types.Get(PlaceType(unit, fn, place)).IsAddressOnly()) {
              throw InternalError(
                  "lir verify: a value is put into storage that is only "
                  "addressable");
            }
          }},
      destination);
}

// Whether `op` moves the address `lhs` by a count, as C's pointer arithmetic
// does, rather than computing over two values of one type.
auto MovesAnAddress(const CompilationUnit& unit, BinaryOp op, TypeId lhs)
    -> bool {
  if (!unit.types.Get(lhs).Is<PointerType>()) {
    return false;
  }
  switch (BinaryAnswerOf(op)) {
    case BinaryAnswer::kOperandType:
      return true;
    case BinaryAnswer::kOneBit:
      return false;
  }
  throw InternalError("lir verify: unknown binary answer");
}

// An operator computes over two values of one type, as rustc's MIR requires of
// its binary operators, and answers one of that type unless it compares. Two
// integers of one width and different signedness are one type to a target that
// keeps signedness on the instruction, so it could not find the difference.
void RequireOperatorWellFormed(
    const CompilationUnit& unit, const Function& fn, const BinaryInstr& binary,
    TypeId result_type) {
  const TypeId lhs = OperandType(fn, binary.lhs);
  const TypeId rhs = OperandType(fn, binary.rhs);
  if (MovesAnAddress(unit, binary.op, lhs)) {
    if (!unit.types.Get(rhs).Is<MachineIntType>()) {
      throw InternalError(
          "lir verify: an address is moved by something other than a machine "
          "integer");
    }
  } else if (lhs != rhs) {
    throw InternalError(
        std::format(
            "lir verify: '{}' computes over values of two types, {} and {}",
            BinaryOpName(binary.op), unit.types.Get(lhs).KindName(),
            unit.types.Get(rhs).KindName()));
  }
  switch (BinaryAnswerOf(binary.op)) {
    case BinaryAnswer::kOperandType:
      if (result_type != lhs) {
        throw InternalError(
            std::format(
                "lir verify: '{}' answers a value of another type than the "
                "values it computes over",
                BinaryOpName(binary.op)));
      }
      return;
    case BinaryAnswer::kOneBit:
      return;
  }
  throw InternalError("lir verify: unknown binary answer");
}

// A switch transfers on a machine integer and names each value once, so that
// which target a value goes to is settled by the switch.
void RequireSwitchWellFormed(
    const CompilationUnit& unit, const Function& fn,
    const SwitchTerm& dispatch) {
  if (!unit.types.Get(OperandType(fn, dispatch.discriminant))
           .Is<MachineIntType>()) {
    throw InternalError(
        "lir verify: a switch transfers on something other than a machine "
        "integer");
  }
  std::vector<std::int64_t> values;
  values.reserve(dispatch.targets.size());
  for (const SwitchTarget& target : dispatch.targets) {
    values.push_back(target.value);
  }
  std::ranges::sort(values);
  if (const auto twice = std::ranges::adjacent_find(values);
      twice != values.end()) {
    throw InternalError(
        std::format("lir verify: a switch names the value {} twice", *twice));
  }
}

// A tagged union is tagged only with a member its type has.
void RequireOverlaidMember(
    const CompilationUnit& unit, TypeId type, base::ComponentIndex member) {
  const std::optional<std::span<const TypeId>> members =
      OverlaidMembers(unit, type);
  if (!members.has_value() || member.value >= members->size()) {
    throw InternalError(
        "lir verify: a tagged union is tagged holding a member its type does "
        "not have");
  }
}

void VerifyRvalue(
    const CompilationUnit& unit, const Function& fn, const Rvalue& value,
    TypeId result_type);

void VerifyInstr(
    const CompilationUnit& unit, const Function& fn,
    const std::vector<bool>& allocated, const Instr& instr) {
  std::visit(
      Overloaded{
          [&](const AssignInstr& assign) {
            const TypeId type = DestinationType(unit, fn, assign.destination);
            RequireInitializes(
                unit, fn, allocated, assign.destination,
                MakesValue(unit, fn, assign.value, type));
            VerifyRvalue(unit, fn, assign.value, type);
          },
          // A store puts a value of the place's type into storage that can
          // hold one.
          [&](const StoreInstr& store) {
            RequireDesignatedBitsOnlyStored(unit, fn, store.place, true);
            RequireSlicesWellFormed(unit, fn, store.place);
            const TypeId place_type = PlaceType(unit, fn, store.place);
            if (unit.types.Get(place_type).IsAddressOnly()) {
              throw InternalError(
                  "lir verify: store into a place whose storage is only "
                  "addressable");
            }
            const TypeId value_type = OperandType(fn, store.value);
            if (value_type != place_type) {
              throw InternalError(
                  std::format(
                      "lir verify: store value type does not match its place "
                      "type (value Type[{}], place Type[{}])",
                      value_type.value, place_type.value));
            }
          },
          [&](const StorageInstr& storage) {
            // A made value's bytes come into use with the instruction that
            // makes it, so only a slot is stated to.
            switch (storage.op) {
              case StorageInstr::Op::kLive:
                if (!fn.locals.Get(storage.of).NamesStorage()) {
                  throw InternalError(
                      "lir verify: storage is stated to come into use for a "
                      "value that is not a slot");
                }
                break;
              case StorageInstr::Op::kDead:
                break;
            }
          },
          [&](const BeginStorageInstr& begun) {
            PlaceType(unit, fn, begun.place);
          },
          [&](const EndStorageInstr& ended) {
            PlaceType(unit, fn, ended.place);
          },
          // Only an object has a class to be given.
          [&](const SetObjectClassInstr& set) {
            if (!unit.types.Get(set.cls).Is<ObjectType>()) {
              throw InternalError(
                  "lir verify: something other than an object is given a "
                  "class");
            }
          },
          // A union is tagged in storage holding nothing yet, which the member
          // made after it then initializes.
          [&](const SetDiscriminantInstr& set) {
            RequireInitializes(unit, fn, allocated, set.place, true);
            RequireOverlaidMember(
                unit, PlaceType(unit, fn, set.place), set.member);
          },
          // A closure is given its vtable in storage holding nothing yet, which
          // the captures made after it then initialize.
          [&](const SetClosureVTableInstr& set) {
            RequireInitializes(unit, fn, allocated, set.place, true);
            if (!unit.types.Get(PlaceType(unit, fn, set.place))
                     .Is<ClosureType>()) {
              throw InternalError(
                  "lir verify: something other than a closure is given a "
                  "closure's vtable");
            }
          },
          // What replaces a value is made where it lies, so it has to be a
          // value made, and of the type the storage holds.
          [&](const EndAndReplaceInstr& replaced) {
            const TypeId place_type = PlaceType(unit, fn, replaced.place);
            if (unit.types.Get(place_type).IsAddressOnly()) {
              throw InternalError(
                  "lir verify: a value is ended and replaced in storage that "
                  "is only addressable");
            }
            if (!MakesValue(unit, fn, replaced.value, place_type)) {
              throw InternalError(
                  "lir verify: a value is replaced by nothing made");
            }
            VerifyRvalue(unit, fn, replaced.value, place_type);
          }},
      instr.data);
}

void VerifyRvalue(
    const CompilationUnit& unit, const Function& fn, const Rvalue& value,
    TypeId result_type) {
  // A read answers a value of the type its place holds, and storage reached
  // only through its address holds none.
  const auto verify_read = [&](const Place& place) {
    RequireDesignatedBitsOnlyStored(unit, fn, place, false);
    RequireSlicesWellFormed(unit, fn, place);
    const TypeId place_type = PlaceType(unit, fn, place);
    if (unit.types.Get(place_type).IsAddressOnly()) {
      throw InternalError(
          "lir verify: load of a place whose storage is only addressable");
    }
    if (result_type != place_type) {
      throw InternalError(
          std::format(
              "lir verify: load result type does not match its place type "
              "(result Type[{}], a {}; place Type[{}], a {})",
              result_type.value, unit.types.Get(result_type).KindName(),
              place_type.value, unit.types.Get(place_type).KindName()));
    }
  };
  std::visit(
      Overloaded{
          [&](const LoadInstr& load) { verify_read(load.place); },
          [&](const AddrOfInstr& addr) {
            RequireDesignatedBitsOnlyStored(unit, fn, addr.place, false);
            if (std::ranges::any_of(addr.place.chain, [](const auto& step) {
                  return std::holds_alternative<SliceProjection>(step);
                })) {
              throw InternalError(
                  "lir verify: an address is taken of bits, which lie at no "
                  "address of their own");
            }
            const TypeId place_type = PlaceType(unit, fn, addr.place);
            const Type& result = unit.types.Get(result_type);
            const std::optional<TypeId> pointee = result.Pointee();
            // A reference states the values the storage it names holds rather
            // than that storage's own type: what it is lent may be a
            // subscribable variable or storage nothing subscribes to, and the
            // body holding it is lowered once for both (LRM 13.5.2). Every
            // other address names the storage it points at.
            const TypeId named =
                result.IsDeclaredBy(support::LibraryDecl::kVariableReference)
                    ? LentValues(unit, place_type)
                    : place_type;
            if (!pointee || *pointee != named) {
              throw InternalError(
                  "lir verify: address-of result does not name what its place "
                  "holds");
            }
          },
          // Between two integral values a cast only renames what the program
          // holds the bits to be, so the two must be one type: where they are
          // not, the reshape meant to precede this is missing and the value
          // silently changes width.
          [&](const CastInstr& cast) {
            const auto* from = unit.types.Get(OperandType(fn, cast.operand))
                                   .As<IntegralType>();
            const auto* to = unit.types.Get(result_type).As<IntegralType>();
            if (from != nullptr && to != nullptr && *from != *to) {
              throw InternalError(
                  "lir verify: cast changes its value's representation");
            }
          },
          [&](const DiscriminantInstr& read) {
            if (!IsTaggedUnion(unit, PlaceType(unit, fn, read.place))) {
              throw InternalError(
                  "lir verify: a tag is read of something that is no tagged "
                  "union");
            }
          },
          [&](const CallInstr& call) {
            RequireCallWellFormed(
                unit, fn, call.target, call.args, result_type);
          },
          [&](const AggregateInstr& built) {
            const auto positions = [&] -> std::optional<std::uint64_t> {
              if (const auto* array =
                      unit.types.Get(result_type).As<ArrayType>()) {
                return array->size;
              }
              return ProductElements(unit, result_type)
                  .transform([](std::span<const TypeId> components) {
                    return static_cast<std::uint64_t>(components.size());
                  });
            }();
            if (positions != built.parts.size()) {
              throw InternalError(
                  "lir verify: an aggregate is built of something other than "
                  "every part its type places");
            }
            // Only a value whose copy is its bytes is copied out of data; any
            // other is made where it lies, part by part.
            if (!std::holds_alternative<TrivialStep>(
                    StepOf(unit, result_type, support::ValueStep::kCopy))) {
              throw InternalError(
                  "lir verify: an aggregate is built of a type whose copy is "
                  "not its bytes");
            }
            for (const Operand& part : built.parts) {
              const bool laid_out_as_data = std::visit(
                  Overloaded{
                      [](const ConstOperand&) { return true; },
                      [](const ConstantRef&) { return true; },
                      [](const Use&) { return false; },
                      [](const LayoutConst&) { return false; },
                      [](const PromiseAddress&) { return false; }},
                  part);
              if (!laid_out_as_data) {
                throw InternalError(
                    "lir verify: an aggregate is built of a part that is no "
                    "constant the unit lays out as data");
              }
            }
          },
          [&](const BinaryInstr& binary) {
            RequireOperatorWellFormed(unit, fn, binary, result_type);
          },
          [](const UnaryInstr&) {},
          [&](const UseInstr& use) {
            if (OperandType(fn, use.operand) != result_type) {
              throw InternalError(
                  "lir verify: a value moved in is of another type than where "
                  "it goes");
            }
          }},
      value);
}

// Whether an instruction calls something that can be unwound out of.
auto CallsWhatCanUnwind(
    const CompilationUnit& unit, const Function& fn, const Instr& instr)
    -> bool {
  if (const auto* assign = std::get_if<AssignInstr>(&instr.data)) {
    const auto* call = std::get_if<CallInstr>(&assign->value);
    return call != nullptr &&
           CallCanUnwind(
               unit, call->target,
               DestinationType(unit, fn, assign->destination));
  }
  if (const auto* replaced = std::get_if<EndAndReplaceInstr>(&instr.data)) {
    const auto* call = std::get_if<CallInstr>(&replaced->value);
    return call != nullptr &&
           CallCanUnwind(
               unit, call->target, PlaceType(unit, fn, replaced->place));
  }
  return false;
}

// Two rules about unwinding.
//
// A cleanup leaves only by running to its end: a block reached only by
// unwinding calls nothing that can be unwound out of, goes on only to another
// such block, on out of the body, or to where the body takes what is
// unwinding, and is reached only that way -- from a call naming it, from
// another such block, or from a taking point handing on what is not the
// design's. Where unwinding is taken, control goes on in an ordinary block.
//
// A function declared not to unwind lets no unwinding out of it, so its
// `nounwind` is true: nothing in it goes on unwinding out of the body, from a
// call or from a taking point. A taking point carries on whatever is not the
// design's, so no call in such a function can be unwound out of at all.
void VerifyUnwinding(
    const CompilationUnit& unit, const Function& fn, bool cannot_unwind) {
  const auto is_cleanup = [&](BlockId id) {
    return fn.blocks.Get(id).is_cleanup;
  };
  const auto refuse = [](std::string_view what) {
    throw InternalError(
        std::format("lir verify: {} -- please report this as a bug", what));
  };
  for (const BasicBlock& block : fn.blocks) {
    for (const Instr& instr : block.instrs) {
      const diag::FailureContext at(instr.span);
      if (!CallsWhatCanUnwind(unit, fn, instr)) {
        continue;
      }
      if (block.is_cleanup) {
        refuse(
            "a block reached only by unwinding calls something that can be "
            "unwound out of");
      }
      if (cannot_unwind) {
        refuse(
            "a function declared not to unwind calls something that can be "
            "unwound out of with nothing in it to take what unwinds");
      }
    }
    const diag::FailureContext ended_at(block.terminator.span);
    const auto goes_on_alike = [&](BlockId target) {
      if (is_cleanup(target) != block.is_cleanup) {
        refuse(
            "control passes between a block reached only by unwinding and an "
            "ordinary one other than by unwinding or by taking it");
      }
    };
    std::visit(
        Overloaded{
            [&](const InvokeTerm& call) {
              if (block.is_cleanup) {
                refuse(
                    "a block reached only by unwinding names one to unwind to");
              }
              if (!CallCanUnwind(
                      unit, call.call.target,
                      DestinationType(unit, fn, call.destination))) {
                refuse(
                    "a call names a block to unwind to though its callee "
                    "cannot be unwound out of");
              }
              if (!is_cleanup(call.unwind) || is_cleanup(call.returned)) {
                refuse(
                    "a call unwinds to an ordinary block or returns to one "
                    "reached only by unwinding");
              }
            },
            [&](const ReceiveDepartureTerm& taken) {
              if (!block.is_cleanup) {
                refuse(
                    "unwinding is taken somewhere other than on a way out by "
                    "unwinding");
              }
              if (is_cleanup(taken.then)) {
                refuse(
                    "what is taken goes on in a block reached only by "
                    "unwinding");
              }
              if (!is_cleanup(taken.otherwise)) {
                refuse("what is not taken goes on in an ordinary block");
              }
            },
            [&](const UnwindResumeTerm&) {
              if (!block.is_cleanup) {
                refuse("an ordinary block goes on unwinding");
              }
              if (cannot_unwind) {
                refuse("a function declared not to unwind goes on unwinding");
              }
            },
            [&](const BranchTerm& branch) { goes_on_alike(branch.target); },
            [&](const CondBranchTerm& branch) {
              goes_on_alike(branch.if_true);
              goes_on_alike(branch.if_false);
            },
            [&](const SwitchTerm& dispatch) {
              for (const SwitchTarget& target : dispatch.targets) {
                goes_on_alike(target.target);
              }
              goes_on_alike(dispatch.otherwise);
            },
            [&](const SuspendTerm& suspension) {
              goes_on_alike(suspension.resume);
              goes_on_alike(suspension.abandoned);
            },
            [](const ReturnTerm&) {}, [](const AbandonTerm&) {},
            [](const DepartTerm&) {}, [](const UnreachableTerm&) {}},
        block.terminator.data);
  }
}

// A type's default is reached through what the type is told to the library by,
// with no call stating what it answers.
void VerifyDefaults(const CompilationUnit& unit) {
  for (const auto& [operation, function] : unit.type_operations) {
    if (function.has_value() &&
        operation.answers ==
            support::ValueOperation{support::DefaultItem::kDeclaredDefault} &&
        unit.functions.Get(*function).result_type != operation.type) {
      throw InternalError(
          "lir verify: a type's default answers a value of another type");
    }
  }
}

void VerifyFunction(const CompilationUnit& unit, FunctionId id) {
  const FunctionDecl& declared = unit.functions.Declaration(id);
  const Function& fn = unit.functions.Get(id);
  const auto in_function =
      diag::FailureContext::InFunction(declared.name, fn.span);
  const bool cannot_unwind = !declared.can_unwind;
  const bool is_coroutine = IsCoroutine(unit, fn);
  const std::vector<bool> allocated = AllocatedStorage(fn);
  for (const BasicBlock& block : fn.blocks) {
    for (const Instr& instr : block.instrs) {
      const diag::FailureContext at(instr.span);
      VerifyInstr(unit, fn, allocated, instr);
    }
    const diag::FailureContext ended_at(block.terminator.span);
    if (const auto* call = std::get_if<InvokeTerm>(&block.terminator.data)) {
      RequireInitializes(
          unit, fn, allocated, call->destination,
          CallMakesValue(call->call.target));
      RequireCallWellFormed(
          unit, fn, call->call.target, call->call.args,
          DestinationType(unit, fn, call->destination));
    }
    if (const auto* dispatch =
            std::get_if<SwitchTerm>(&block.terminator.data)) {
      RequireSwitchWellFormed(unit, fn, *dispatch);
    }
    // A branch goes one of two ways, so it is taken on a value that is one of
    // two.
    if (const auto* branch =
            std::get_if<CondBranchTerm>(&block.terminator.data);
        branch != nullptr && !unit.types.Get(OperandType(fn, branch->condition))
                                  .Is<MachineBoolType>()) {
      throw InternalError(
          "lir verify: a branch is taken on something other than a machine "
          "boolean");
    }
    if (const auto* taken =
            std::get_if<ReceiveDepartureTerm>(&block.terminator.data)) {
      RequireInitializes(
          unit, fn, allocated, taken->departure,
          CallMakesValue(ReceiveDepartureCall().target));
    }
    // Only a body whose call protocol is the coroutine one can hand control
    // back to the scheduler; a suspension anywhere else has no one to resume
    // it. An abandonment is reached only from a suspension, so it is bounded
    // by the same fact, and so is completing an execution with a departure,
    // which only the top of one can do.
    const bool coroutine_only =
        std::holds_alternative<SuspendTerm>(block.terminator.data) ||
        std::holds_alternative<AbandonTerm>(block.terminator.data) ||
        std::holds_alternative<DepartTerm>(block.terminator.data);
    if (coroutine_only && !is_coroutine) {
      throw InternalError(
          "lir verify: a suspension, or a completion with a departure, appears "
          "in a body whose result type is not a coroutine");
    }
  }
  VerifyUnwinding(unit, fn, cannot_unwind);
}

// Tells `named` each local a statement names and each constant it states, as
// rustc's MIR visitor does through `visit_local` and `visit_const_operand`.
template <typename Named>
class OperandVisitor {
 public:
  explicit OperandVisitor(const Named& named) : named_(&named) {
  }

  void VisitOperand(const Operand& operand) const {
    std::visit(
        Overloaded{
            [&](const Use& use) { (*named_)(use.value); },
            [&](const ConstOperand& constant) { (*named_)(constant); },
            [](const ConstantRef&) {}, [](const LayoutConst&) {},
            [](const PromiseAddress&) {}},
        operand);
  }

  void VisitPlace(const Place& place) const {
    VisitOperand(place.base);
    for (const Projection& step : place.chain) {
      std::visit(
          Overloaded{
              [](const DerefProjection&) {}, [](const MemberProjection&) {},
              [](const ComponentProjection&) {},
              [&](const ElementProjection& element) {
                VisitOperands(element.coordinates);
              },
              [&](const SliceProjection& slice) { VisitOperand(slice.start); },
              [&](const IndexProjection& at) { VisitOperand(at.index); }},
          step);
    }
  }

  void VisitDestination(const Destination& destination) const {
    std::visit(
        Overloaded{
            [&](const Transient& defined) { (*named_)(defined.value); },
            [&](const Place& place) { VisitPlace(place); }},
        destination);
  }

  void VisitCall(const CallInstr& call) const {
    if (const auto* indirect = std::get_if<IndirectTarget>(&call.target)) {
      VisitOperand(indirect->callee);
    }
    VisitOperands(call.args);
  }

  void VisitRvalue(const Rvalue& value) const {
    std::visit(
        Overloaded{
            [&](const CallInstr& call) { VisitCall(call); },
            [&](const AggregateInstr& whole) { VisitOperands(whole.parts); },
            [&](const DiscriminantInstr& read) { VisitPlace(read.place); },
            [&](const LoadInstr& load) { VisitPlace(load.place); },
            [&](const AddrOfInstr& address) { VisitPlace(address.place); },
            [&](const BinaryInstr& binary) {
              VisitOperand(binary.lhs);
              VisitOperand(binary.rhs);
            },
            [&](const UnaryInstr& unary) { VisitOperand(unary.operand); },
            [&](const CastInstr& cast) { VisitOperand(cast.operand); },
            [&](const UseInstr& use) { VisitOperand(use.operand); }},
        value);
  }

  void VisitInstr(const InstrData& instr) const {
    std::visit(
        Overloaded{
            [&](const AssignInstr& assign) {
              VisitDestination(assign.destination);
              VisitRvalue(assign.value);
            },
            [&](const StoreInstr& store) {
              VisitPlace(store.place);
              VisitOperand(store.value);
            },
            // States when a local's bytes are in use, and uses none of them.
            [](const StorageInstr&) {},
            [&](const BeginStorageInstr& begun) { VisitPlace(begun.place); },
            [&](const EndStorageInstr& ended) { VisitPlace(ended.place); },
            [&](const SetObjectClassInstr& set) { VisitOperand(set.object); },
            [&](const SetDiscriminantInstr& set) { VisitPlace(set.place); },
            [&](const SetClosureVTableInstr& set) { VisitPlace(set.place); },
            [&](const EndAndReplaceInstr& replaced) {
              VisitPlace(replaced.place);
              VisitRvalue(replaced.value);
            }},
        instr);
  }

  void VisitTerminator(const TerminatorData& terminator) const {
    std::visit(
        Overloaded{
            [](const ReturnTerm&) {}, [](const BranchTerm&) {},
            [](const SuspendTerm&) {}, [](const AbandonTerm&) {},
            [](const UnwindResumeTerm&) {}, [](const UnreachableTerm&) {},
            [&](const CondBranchTerm& branch) {
              VisitOperand(branch.condition);
            },
            [&](const SwitchTerm& dispatch) {
              VisitOperand(dispatch.discriminant);
            },
            [&](const DepartTerm& depart) { VisitOperand(depart.departure); },
            [&](const InvokeTerm& invoke) {
              VisitDestination(invoke.destination);
              VisitCall(invoke.call);
            },
            [&](const ReceiveDepartureTerm& taken) {
              VisitDestination(taken.departure);
            }},
        terminator);
  }

 private:
  void VisitOperands(const std::vector<Operand>& operands) const {
    for (const Operand& operand : operands) {
      VisitOperand(operand);
    }
  }

  const Named* named_;
};

// A constant carries no type of its own, so whatever holds it states one it can
// be a value of: a target reads the constant's bytes by that type, and one of
// another kind is laid out as something else without a sign of it.
void RequireConstantOfType(
    const CompilationUnit& unit, TypeId type, const Constant& constant) {
  const Type& stated = unit.types.Get(type);
  const auto refusal = [&](std::string_view what) {
    return std::format(
        "lir verify: {} is stated as a value of a type it is no value of, a "
        "{} -- please report this as a bug",
        what, stated.KindName());
  };
  const auto require = [&](bool holds, std::string_view what) {
    if (!holds) throw InternalError(refusal(what));
  };
  const auto require_parts = [&](std::span<const Constant> parts,
                                 std::span<const TypeId> types) {
    require(parts.size() == types.size(), "a structure of another shape");
    for (std::size_t i = 0; i < parts.size(); ++i) {
      RequireConstantOfType(unit, types[i], parts[i]);
    }
  };
  std::visit(
      Overloaded{
          [&](const ConstantInt&) {
            require(
                stated.Is<MachineIntType>() || stated.Is<MachineBoolType>(),
                "a machine integer");
          },
          [&](const ConstantOffsetOf&) {
            require(stated.Is<MachineIntType>(), "a member's offset");
          },
          [&](const ConstantIntegral&) {
            require(stated.Is<IntegralType>(), "an integral value");
          },
          [&](const ConstantFloating&) {
            require(
                stated.Is<RealType>() || stated.Is<MachineFloatType>(),
                "a floating-point value");
          },
          // Every type that refers has a value naming nothing.
          [&](const ConstantNull&) {
            require(
                stated.Is<PointerType>() || stated.Is<MachineCStringType>() ||
                    stated.Is<MachineFunctionType>() ||
                    stated.Is<ManagedRefType>() ||
                    stated.Is<UnmanagedRefType>(),
                "a null");
          },
          [&](const ConstantPointer&) {
            require(
                stated.Is<PointerType>() || stated.Is<MachineCStringType>() ||
                    stated.Is<MachineFunctionType>(),
                "an address");
          },
          [&](const ConstantRecord& record) {
            if (stated.Is<VoidType>()) {
              require_parts(record.parts, {});
              return;
            }
            const auto members = stated.Is<LibraryType>()
                                     ? ComponentTypes(unit, type)
                                     : ProductElements(unit, type);
            require(members.has_value(), "a structure");
            require_parts(record.parts, *members);
          },
          [&](const ConstantArray& array) {
            const auto* run = stated.As<ArrayType>();
            if (run == nullptr || run->size != array.elements.size()) {
              throw InternalError(refusal("a run of values"));
            }
            for (const Constant& element : array.elements) {
              RequireConstantOfType(unit, run->element, element);
            }
          },
          [&](const ConstantSpan& span) {
            const auto* view = stated.As<MachineSpanType>();
            const auto* viewed =
                unit.types.Get(unit.constants.Get(span.array).type)
                    .As<ArrayType>();
            require(
                view != nullptr && viewed != nullptr &&
                    view->element == viewed->element,
                "a view of a run of values");
          }},
      constant.value);
}

// Holds every constant the unit states, as data or as an operand, to the type
// it is stated at.
void VerifyConstants(const CompilationUnit& unit) {
  for (const ConstantDecl& constant : unit.constants) {
    RequireConstantOfType(unit, constant.type, constant.value);
  }
  for (const GlobalConstant& definition : unit.definitions) {
    RequireConstantOfType(unit, definition.type, definition.initializer);
  }
  const auto named = Overloaded{
      [](LocalId) {},
      [&](const ConstOperand& constant) {
        RequireConstantOfType(unit, constant.type, constant.value);
      }};
  const OperandVisitor visit(named);
  for (const FunctionId id : unit.functions.Ids()) {
    const Function& fn = unit.functions.Get(id);
    const auto in_function = diag::FailureContext::InFunction(
        unit.functions.Declaration(id).name, fn.span);
    for (const BasicBlock& block : fn.blocks) {
      for (const Instr& instr : block.instrs) {
        const diag::FailureContext at(instr.span);
        visit.VisitInstr(instr.data);
      }
      const diag::FailureContext ended_at(block.terminator.span);
      visit.VisitTerminator(block.terminator.data);
    }
  }
}

// Whether control leaves the body at `terminator`.
auto LeavesTheBody(const TerminatorData& terminator) -> bool {
  return std::visit(
      Overloaded{
          [](const ReturnTerm&) { return true; },
          [](const AbandonTerm&) { return true; },
          [](const DepartTerm&) { return true; },
          [](const UnwindResumeTerm&) { return true; },
          [](const BranchTerm&) { return false; },
          [](const CondBranchTerm&) { return false; },
          [](const SwitchTerm&) { return false; },
          [](const SuspendTerm&) { return false; },
          [](const UnreachableTerm&) { return false; },
          [](const InvokeTerm&) { return false; },
          [](const ReceiveDepartureTerm&) { return false; }},
      terminator);
}

// Follows a body's storage along its control flow: which locals' bytes are in
// use, and which locals begun are there, on the way to each point.
//
// The blocks of a design nest, so what is begun where ways meet is what the
// blocks open there declare, the same on each of them. What is in use is not:
// unwinding leaves bytes in use that another way there has put out of use, so
// what may be named is what is in use on every way, and what is left to end is
// what is in use on some way. A value is made apart from its bytes coming into
// use, since a call unwound out of leaves the bytes and no value in them, as
// rustc's `MaybeUninitializedPlaces` holds a call's place initialized only
// where the call returned.
class StorageCheck {
 public:
  StorageCheck(const CompilationUnit& unit, const Function& fn)
      : unit_(&unit),
        fn_(&fn),
        followed_as_(fn.locals.size()),
        held_in_(fn.locals.size()),
        reached_(fn.blocks.size()) {
    for (const BasicBlock& block : fn.blocks) {
      if (const auto* call = std::get_if<InvokeTerm>(&block.terminator.data)) {
        Hold(
            call->destination,
            LocalHolding(unit, fn, call->destination, call->call.target));
      }
      for (const Instr& instr : block.instrs) {
        if (const auto* assign = std::get_if<AssignInstr>(&instr.data)) {
          Hold(
              assign->destination,
              LocalHolding(unit, fn, assign->destination, assign->value));
        }
        if (const auto* storage = std::get_if<StorageInstr>(&instr.data);
            storage != nullptr && storage->op == StorageInstr::Op::kLive) {
          Follow(storage->of);
        }
        if (const auto* begun = std::get_if<BeginStorageInstr>(&instr.data)) {
          if (const std::optional<LocalId> local = WholeLocal(begun->place)) {
            begins_[Follow(*local)] = true;
          }
        }
      }
    }
  }

  void Run() {
    Reach(
        kStartBlock, Open{
                         .in_use = std::vector<bool>(begins_.size()),
                         .to_end = std::vector<bool>(begins_.size()),
                         .made = std::vector<bool>(begins_.size()),
                         .begun = std::vector<bool>(begins_.size())});
    while (!pending_.empty()) {
      const BlockId at = pending_.back();
      pending_.pop_back();
      Open open = *reached_[at.value];
      const BasicBlock& block = fn_->blocks.Get(at);
      for (const Instr& instr : block.instrs) {
        Pass(instr.data, open);
      }
      const diag::FailureContext ended_at(block.terminator.span);
      ComeIntoUse(MadeBy(block.terminator.data), open);
      if (const auto* call = std::get_if<InvokeTerm>(&block.terminator.data)) {
        Reach(call->unwind, open);
        BeMade(MadeBy(block.terminator.data), open);
        Reach(call->returned, open);
        continue;
      }
      for (const BlockId next : SuccessorsOf(block.terminator.data)) {
        Reach(next, open);
      }
    }
    for (const BlockId at : fn_->blocks.Ids()) {
      if (reached_[at.value].has_value()) {
        Check(fn_->blocks.Get(at), *reached_[at.value]);
      }
    }
  }

 private:
  // A bit for each local followed. A bit rather than an entry of a set,
  // because one is kept for each block, as rustc's dataflow keeps its own.
  struct Open {
    std::vector<bool> in_use;
    // Of the values made, whose bytes some way here has not put out of use.
    std::vector<bool> to_end;
    // Whether the bytes hold the value made in them.
    std::vector<bool> made;
    std::vector<bool> begun;
  };

  // Records that the transient `destination` defines lies in the bytes of
  // `holding`, and follows it where they are its own.
  void Hold(const Destination& destination, std::optional<LocalId> holding) {
    const auto* defined = std::get_if<Transient>(&destination);
    if (defined == nullptr || !holding.has_value()) {
      return;
    }
    if (*holding == defined->value) {
      Follow(defined->value);
    } else {
      held_in_[defined->value.value] = holding;
    }
  }

  // The bit of the value `destination` is where a value of its own is made.
  // Nothing brings a transient's bytes into use but making it.
  [[nodiscard]] auto MadeAt(const Destination& destination) const
      -> std::optional<std::size_t> {
    const auto* defined = std::get_if<Transient>(&destination);
    return defined == nullptr ? std::nullopt
                              : followed_as_[defined->value.value];
  }
  [[nodiscard]] auto MadeBy(const InstrData& instr) const
      -> std::optional<std::size_t> {
    const auto* assign = std::get_if<AssignInstr>(&instr);
    return assign == nullptr ? std::nullopt : MadeAt(assign->destination);
  }
  [[nodiscard]] auto MadeBy(const TerminatorData& terminator) const
      -> std::optional<std::size_t> {
    const auto* call = std::get_if<InvokeTerm>(&terminator);
    return call == nullptr ? std::nullopt : MadeAt(call->destination);
  }

  static void ComeIntoUse(std::optional<std::size_t> made, Open& open) {
    if (made.has_value()) {
      open.in_use[*made] = true;
      open.to_end[*made] = true;
    }
  }

  static void BeMade(std::optional<std::size_t> made, Open& open) {
    if (made.has_value()) {
      open.made[*made] = true;
    }
  }

  // The bytes of a value about to be made, which no way here may have left in
  // use.
  static void CheckMade(std::optional<std::size_t> made, const Open& open) {
    if (made.has_value() && open.to_end[*made]) {
      Refuse("a value is made again while its bytes are in use");
    }
  }

  // The bit `local` is followed as, given one where it has none yet.
  auto Follow(LocalId local) -> std::size_t {
    std::optional<std::size_t>& bit = followed_as_[local.value];
    if (!bit.has_value()) {
      bit = begins_.size();
      begins_.push_back(false);
    }
    return *bit;
  }

  // The bit of the local whose whole storage `place` is, where it is one's
  // that is followed.
  [[nodiscard]] auto BitOf(const Place& place) const
      -> std::optional<std::size_t> {
    const std::optional<LocalId> local = WholeLocal(place);
    return local.has_value() ? followed_as_[local->value] : std::nullopt;
  }

  [[noreturn]] static void Refuse(std::string_view what) {
    throw InternalError(
        std::format("lir verify: {} -- please report this as a bug", what));
  }

  // The local whose whole storage `place` is, where it is one's.
  [[nodiscard]] auto WholeLocal(const Place& place) const
      -> std::optional<LocalId> {
    if (!place.chain.empty() || !IsPlaceLocal(*fn_, place.base)) {
      return std::nullopt;
    }
    return std::get<Use>(place.base).value;
  }

  // Takes `open` past an instruction.
  void Pass(const InstrData& instr, Open& open) const {
    if (const auto* storage = std::get_if<StorageInstr>(&instr)) {
      if (const auto bit = followed_as_[storage->of.value]) {
        open.in_use[*bit] = storage->op == StorageInstr::Op::kLive;
        open.to_end[*bit] = false;
        open.made[*bit] = false;
      }
    } else if (const auto made = MadeBy(instr)) {
      ComeIntoUse(made, open);
      BeMade(made, open);
    } else if (const auto* begun = std::get_if<BeginStorageInstr>(&instr)) {
      if (const auto bit = BitOf(begun->place)) {
        open.begun[*bit] = true;
      }
    } else if (const auto* ended = std::get_if<EndStorageInstr>(&instr)) {
      if (const auto bit = BitOf(ended->place)) {
        open.begun[*bit] = false;
      }
    }
  }

  // One more way to `at`, with `open` on it.
  void Reach(BlockId at, const Open& open) {
    std::optional<Open>& known = reached_[at.value];
    if (!known.has_value()) {
      known = open;
      pending_.push_back(at);
      return;
    }
    if (known->begun != open.begun) {
      Refuse("a variable is there on one way to a block and not on another");
    }
    bool changed = false;
    for (std::size_t bit = 0; bit < known->in_use.size(); ++bit) {
      if (known->in_use[bit] && !open.in_use[bit]) {
        known->in_use[bit] = false;
        changed = true;
      }
      if (known->made[bit] && !open.made[bit]) {
        known->made[bit] = false;
        changed = true;
      }
      if (!known->to_end[bit] && open.to_end[bit]) {
        known->to_end[bit] = true;
        changed = true;
      }
    }
    if (changed) {
      pending_.push_back(at);
    }
  }

  void Check(const BasicBlock& block, Open open) const {
    for (const Instr& instr : block.instrs) {
      const diag::FailureContext at(instr.span);
      if (const auto* begun = std::get_if<BeginStorageInstr>(&instr.data)) {
        const std::optional<std::size_t> bit = BitOf(begun->place);
        if (bit.has_value() && open.begun[*bit]) {
          Refuse("a variable is begun while it is there");
        }
        // Begun by this instruction, so there for the check of what it names.
        Pass(instr.data, open);
        CheckNamed(instr, open);
      } else {
        if (const auto* storage = std::get_if<StorageInstr>(&instr.data)) {
          CheckMadeValueEnds(*storage, open);
        }
        CheckMade(MadeBy(instr.data), open);
        // Made by this instruction, so in use for the check of what it names.
        ComeIntoUse(MadeBy(instr.data), open);
        BeMade(MadeBy(instr.data), open);
        CheckNamed(instr, open);
        Pass(instr.data, open);
      }
      if (CallsWhatCanUnwind(*unit_, *fn_, instr)) {
        CheckLeft(open);
      }
    }
    const diag::FailureContext ended_at(block.terminator.span);
    CheckMade(MadeBy(block.terminator.data), open);
    ComeIntoUse(MadeBy(block.terminator.data), open);
    BeMade(MadeBy(block.terminator.data), open);
    CheckNamed(block.terminator, open);
    if (LeavesTheBody(block.terminator.data)) {
      CheckLeft(open);
      // Unwinding out of the body ends every byte of its frame.
      if (!std::holds_alternative<UnwindResumeTerm>(block.terminator.data) &&
          std::ranges::contains(open.to_end, true)) {
        Refuse("control leaves the body with a value's bytes left in use");
      }
    }
  }

  // A made value's bytes come into use once, so putting them out of use where
  // some way has not brought them in, or has put them out, is one end too many.
  void CheckMadeValueEnds(const StorageInstr& storage, const Open& open) const {
    if (fn_->locals.Get(storage.of).NamesStorage()) {
      return;
    }
    const std::optional<std::size_t> bit = followed_as_[storage.of.value];
    if (!bit.has_value() || !open.in_use[*bit]) {
      Refuse("a value's bytes go out of use where they are not in use");
    }
  }

  void CheckNamed(const Instr& instr, const Open& open) const {
    const auto named = Overloaded{
        [&](LocalId local) { CheckNamedLocal(local, open); },
        [](const ConstOperand&) {}};
    OperandVisitor{named}.VisitInstr(instr.data);
  }

  void CheckNamed(const Terminator& terminator, const Open& open) const {
    const auto named = Overloaded{
        [&](LocalId local) { CheckNamedLocal(local, open); },
        [](const ConstOperand&) {}};
    OperandVisitor{named}.VisitTerminator(terminator.data);
  }

  void CheckNamedLocal(LocalId local, const Open& open) const {
    // A value lying in another local's bytes is there while they are.
    while (held_in_[local.value].has_value()) {
      local = *held_in_[local.value];
    }
    const std::optional<std::size_t> bit = followed_as_[local.value];
    if (!bit.has_value()) {
      return;
    }
    if (!open.in_use[*bit]) {
      Refuse("a local is named with no storage in use");
    }
    if (!fn_->locals.Get(local).NamesStorage() && !open.made[*bit]) {
      Refuse("a value is named that was not made");
    }
    if (begins_[*bit] && !open.begun[*bit]) {
      Refuse("a variable is named that has not begun, or has ended");
    }
  }

  static void CheckLeft(const Open& open) {
    if (std::ranges::contains(open.begun, true)) {
      Refuse("control leaves the body while a variable is there");
    }
  }

  const CompilationUnit* unit_;
  const Function* fn_;
  // The bit of each local some statement brings into use or begins, by the
  // local's id. Any other is in use wherever the body can name it.
  std::vector<std::optional<std::size_t>> followed_as_;
  // By the local's id, the one whose bytes a transient lies in where that is
  // another.
  std::vector<std::optional<LocalId>> held_in_;
  // For each bit, whether some statement begins the local it is for.
  std::vector<bool> begins_;
  // What is open on reaching each block, none for one no way reaches.
  std::vector<std::optional<Open>> reached_;
  std::vector<BlockId> pending_;
};

}  // namespace

void Verify(const CompilationUnit& unit) {
  for (const FunctionId id : unit.functions.Ids()) {
    if (!unit.functions.IsDefined(id)) {
      throw InternalError(
          std::format(
              "lir verify: unit '{}' declares function {} and defines nothing "
              "for it -- please report this as a bug",
              unit.body_name, id.value));
    }
  }
  for (const FunctionId id : unit.functions.Ids()) {
    VerifyFunction(unit, id);
  }
  VerifyConstants(unit);
  VerifyDefaults(unit);
}

void VerifyStorage(const CompilationUnit& unit) {
  for (const FunctionId id : unit.functions.Ids()) {
    const Function& fn = unit.functions.Get(id);
    const auto in_function = diag::FailureContext::InFunction(
        unit.functions.Declaration(id).name, fn.span);
    StorageCheck(unit, fn).Run();
  }
}

}  // namespace lyra::lir
