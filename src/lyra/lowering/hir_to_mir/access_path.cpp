#include "lyra/lowering/hir_to_mir/access_path.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/object_change.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/object_operand.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/part_step.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What a path is taken for at one of its steps: the part's value, the part as
// a place a write lands in, the part designated within a write in progress, or
// a reference to the part.
enum class StepUse : std::uint8_t { kRead, kWrite, kDesignate, kLend };

// Only what has storage identity may be passed by reference -- a variable, a
// property, a member of an unpacked structure, an element of an unpacked
// array (LRM 13.5.2) -- so a step to anything else taken on a reference is a
// producer that lent what the language does not, and a source text doing so is
// refused before this layer.
[[noreturn]] void RefuseReference() {
  throw InternalError(
      "access path: a reference names storage with an identity of its own "
      "(LRM 13.5.2), and this lent path reaches a part that has none");
}

// A path lent is one whose part has storage identity: its steps all reach
// storage, and none of them a member of a union, whose members share one
// storage (LRM 7.3).
void RequireIdentity(const AccessPath& path) {
  const bool through_a_union = std::ranges::any_of(
      path.descent.ToStorage(), [](const DescentStep& step) {
        return std::holds_alternative<StepToTaggedMember>(step.to);
      });
  if (!path.descent.WithinValue().empty() || through_a_union) {
    RefuseReference();
  }
}

// The call that takes one step on a receiver: the entry, what its callee
// states beside the receiver, and what it is handed beside it.
struct StepCall {
  support::BuiltinFn entry;
  std::optional<mir::CallPart> part = std::nullopt;
  std::vector<mir::TypeId> type_arguments = {};
  std::vector<mir::ExprId> arguments;
};

// A step taken by a call answering a reference into what it is taken on,
// whose dereference is the part: an element, read or written, as rustc's
// `*Index::index(&a, i)` and `*IndexMut::index_mut(&mut a, i)` are.
struct ReferenceStep {
  StepCall call;
  support::Mutability mutability;
};

// A member of an untagged union, which is no storage of its own but a view of
// the union's: read as the value of its type the storage's first positions
// hold (LRM 7.3).
struct MemberView {};

// A step read by an operation of the type of what it is taken on, answering
// the part as a value of its own: a window of an array's elements, which the
// array type's own body reads, handed the positions that bound the window and,
// where the program computes it, how many elements it holds, each by reference
// (LRM 7.4.6, 7.10.1, 11.4.14.4). A type the operation is taken at -- a fixed
// window's, whose count it fixes -- is named on the callee.
struct WindowRead {
  support::BuiltinFn answers;
  std::vector<mir::TypeId> type_arguments;
  std::vector<mir::ExprId> positions;
  std::optional<mir::ExprId> count = std::nullopt;
};

// A run of bits of the value a step is taken on, starting at `start`, as wide
// as the part's type (LRM 7.4.1, 11.5.1), and the tag the value has to hold
// where the run is a member of a tagged union (LRM 11.9).
struct SliceStep {
  mir::ExprId start;
  std::optional<mir::TagInBits> required_tag;
};

// How one step is taken: as a field of what it is taken on, as bits of it, by
// a call answering a reference to the part, by a call answering the part, by
// the operation the type of what it is taken on has for it, or as a view of a
// union's storage.
using StepTaken = std::variant<
    mir::FieldRef, SliceStep, ReferenceStep, StepCall, WindowRead, MemberView>;

// An element is reached by a read form and a write form, each answering a
// reference, since reading a position that names no element answers the
// element default and creates nothing while writing one creates or discards it
// (LRM 7.4.5, 7.8.6, 7.8.7); within a write in progress it is designated, and
// on a reference it is referred to.
auto ElementStepTaken(
    StepUse use, support::BuiltinFn read, support::BuiltinFn write,
    support::BuiltinFn designate, support::BuiltinFn lend, mir::ExprId operand)
    -> StepTaken {
  switch (use) {
    case StepUse::kRead:
      return ReferenceStep{
          .call = StepCall{.entry = read, .arguments = {operand}},
          .mutability = support::Mutability::kReadOnly};
    case StepUse::kWrite:
      return ReferenceStep{
          .call = StepCall{.entry = write, .arguments = {operand}},
          .mutability = support::Mutability::kMutable};
    case StepUse::kDesignate:
      return StepCall{.entry = designate, .arguments = {operand}};
    case StepUse::kLend:
      return StepCall{.entry = lend, .arguments = {operand}};
  }
  throw InternalError("access path: unknown step use");
}

// A character is no storage of its own (LRM 6.16), so it is read by the
// string's `getc`; a write puts it with the string's `putc`, which the store
// builds rather than a step.
auto CharacterStepTaken(StepUse use, mir::ExprId position) -> StepTaken {
  switch (use) {
    case StepUse::kRead:
      return StepCall{
          .entry = support::BuiltinFn::kGetc, .arguments = {position}};
    case StepUse::kWrite:
    case StepUse::kDesignate:
    case StepUse::kLend:
      throw InternalError(
          "access path: a character of a string is no storage of its own, so "
          "a write puts it with the string's own operation and nothing is "
          "designated or lent");
  }
  throw InternalError("access path: unknown step use");
}

// A product's component is storage of its own and every component is live at
// once, so reading it and writing it are the one field step (LRM 7.2); within
// a write in progress, and on a reference, it is a step taken on that value.
auto ComponentStep(StepUse use, base::ComponentIndex position) -> StepTaken {
  switch (use) {
    case StepUse::kRead:
    case StepUse::kWrite:
      return mir::FieldRef{mir::ComponentFieldTarget{.position = position}};
    case StepUse::kDesignate:
      return StepCall{
          .entry = support::BuiltinFn::kDesignateComponent,
          .part = mir::CallPart{position},
          .arguments = {}};
    case StepUse::kLend:
      return StepCall{
          .entry = support::BuiltinFn::kReferComponent,
          .part = mir::CallPart{position},
          .arguments = {}};
  }
  throw InternalError("access path: unknown step use");
}

// A member of an untagged union is a view of the union's storage, so it is
// read as a value, and a write landing on it or below it is a write of the
// storage's positions, which the store builds.
auto UnionMemberStep(StepUse use) -> StepTaken {
  switch (use) {
    case StepUse::kRead:
      return MemberView{};
    case StepUse::kWrite:
    case StepUse::kDesignate:
      throw InternalError(
          "access path: a write below a member of an untagged union lands on "
          "the union's storage, which the store builds, and this descent takes "
          "a step into the member for a write");
    case StepUse::kLend:
      RefuseReference();
  }
  throw InternalError("access path: unknown step use");
}

// A tagged union's member lies at the union's own start, under its tag (LRM
// 7.3.2), and is there only while the tag names it, so a read or a write of
// it is the field step whose access checks the tag first (LRM 11.9); within a
// write in progress it is designated, which checks the same where the write
// lands.
auto TaggedMemberStep(StepUse use, base::ComponentIndex position) -> StepTaken {
  switch (use) {
    case StepUse::kRead:
    case StepUse::kWrite:
      return mir::FieldRef{mir::TagCheckedMemberTarget{.position = position}};
    case StepUse::kDesignate:
      return StepCall{
          .entry = support::BuiltinFn::kDesignateMember,
          .part =
              mir::CallPart{mir::TagCheckedMemberTarget{.position = position}},
          .arguments = {}};
    case StepUse::kLend:
      RefuseReference();
  }
  throw InternalError("access path: unknown step use");
}

// A window of elements is several elements rather than one storage (LRM 7.4.6,
// 7.10.1), so it is read by an operation of the array's type answering the
// window as a value of its own, and written by the array's own window write,
// which the store builds rather than a step. An array's window starts at a
// position and takes as many elements as its type holds, which is a type named
// on the callee; a queue's lies between two positions the running program can
// move, and is read as a queue declaring no bound; the elements an array range
// names start at a position and are as many as a count the program computes,
// and are read as a dynamic array, the element default standing where the
// range passes the array (LRM 11.4.14.4).
auto WindowStepTaken(StepUse use, WindowRead read) -> StepTaken {
  switch (use) {
    case StepUse::kRead:
      return read;
    case StepUse::kWrite:
    case StepUse::kDesignate:
      throw InternalError(
          "access path: a window of elements is written by its array's own "
          "window write, which the store builds, and this descent takes a "
          "step into one for a write");
    case StepUse::kLend:
      RefuseReference();
  }
  throw InternalError("access path: unknown step use");
}

// Bits of a packed value are a step of the place the value is, read or written
// as that place is (LRM 7.4.1, 11.5.1), as a field is; no reference the
// program holds ends on them (LRM 13.5.2). A write lands on bits only at the
// end of a path, where the store takes them on the place it reaches, so no
// step a write designates within itself is one.
auto BitsStepTaken(const StepToBits& bits, StepUse use) -> StepTaken {
  switch (use) {
    case StepUse::kRead:
      return SliceStep{.start = bits.start, .required_tag = bits.required_tag};
    case StepUse::kWrite:
    case StepUse::kDesignate:
      throw InternalError(
          "access path: bits are written as a step of the place the store "
          "reaches, and this descent takes a step into them for a write");
    case StepUse::kLend:
      RefuseReference();
  }
  throw InternalError("access path: unknown step use");
}

// A step to bits is at the type the bits are read at, which no
// operand states; a step to a component or a member names it by position, the
// part having a type of its own; a window of elements is as many as its type
// holds, or, named by an array range, as a count the program computes.
auto StepTakenFor(const DescentStep& step, StepUse use) -> StepTaken {
  return std::visit(
      Overloaded{
          [&](const StepToBits& bits) { return BitsStepTaken(bits, use); },
          [&](const StepToWindow& window) -> StepTaken {
            return WindowStepTaken(
                use, WindowRead{
                         .answers = support::BuiltinFn::kElementSlice,
                         .type_arguments = {step.part_type},
                         .positions = {window.start}});
          },
          [&](const StepToElement& element) {
            return ElementStepTaken(
                use, support::BuiltinFn::kElement,
                support::BuiltinFn::kElementMut,
                support::BuiltinFn::kDesignateElement,
                support::BuiltinFn::kReferElement, element.position);
          },
          [&](const StepToAssocElement& element) {
            return ElementStepTaken(
                use, support::BuiltinFn::kAssocElement,
                support::BuiltinFn::kAssocElementMut,
                support::BuiltinFn::kAssocDesignateElement,
                support::BuiltinFn::kAssocReferElement, element.key);
          },
          [&](const StepToCharacter& character) {
            return CharacterStepTaken(use, character.position);
          },
          [&](const StepToQueueWindow& window) -> StepTaken {
            return WindowStepTaken(
                use, WindowRead{
                         .answers = support::BuiltinFn::kQueueSlice,
                         .type_arguments = {},
                         .positions = {window.lowest, window.highest}});
          },
          [&](const StepToArrayRange& range) -> StepTaken {
            return WindowStepTaken(
                use, WindowRead{
                         .answers = support::BuiltinFn::kArrayRange,
                         .type_arguments = {},
                         .positions = {range.start},
                         .count = range.count});
          },
          [&](const StepToComponent& component) {
            return ComponentStep(use, component.position);
          },
          [&](const StepToUnionMember&) { return UnionMemberStep(use); },
          [&](const StepToTaggedMember& member) {
            return TaggedMemberStep(use, member.position);
          }},
      step.to);
}

// Whether a reference a call binds may take `step`, one of the steps to
// storage (LRM 13.5.2): an element, an entry and a component may be passed by
// reference, and a tagged union's member is not among what may.
auto LentByAReference(const DescentStep& step) -> bool {
  return std::visit(
      Overloaded{
          [](const StepToElement&) { return true; },
          [](const StepToAssocElement&) { return true; },
          [](const StepToComponent&) { return true; },
          [](const StepToTaggedMember&) { return false; },
          [](const StepToUnionMember&) { return false; },
          [](const StepToBits&) { return false; },
          [](const StepToWindow&) { return false; },
          [](const StepToQueueWindow&) { return false; },
          [](const StepToArrayRange&) { return false; },
          [](const StepToCharacter&) { return false; }},
      step.to);
}

// The call `call` takes on `receiver`, answering `type`.
auto StepCallExpr(
    const mir::CompilationUnit& unit, mir::Builder block, StepCall call,
    mir::ExprId receiver, mir::TypeId type) -> mir::Expr {
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target = mir::EntryOver(
                          unit, call.entry, block.Get(receiver).type),
                      .receiver = receiver,
                      .part = call.part,
                      .type_arguments = std::move(call.type_arguments)},
              .arguments = std::move(call.arguments)},
      .type = type};
}

// The call a reference step takes on `receiver`, answering a reference to the
// part, of type `type`, at the step's mutability.
auto ReferenceStepCall(
    const mir::CompilationUnit& unit, mir::Builder block, ReferenceStep step,
    mir::ExprId receiver, mir::TypeId type) -> mir::Expr {
  return StepCallExpr(
      unit, block, std::move(step.call), receiver,
      unit.types.Intern(
          mir::Type{mir::ReferenceType{
              .referent = type, .mutability = step.mutability}}));
}

// What a reference step answers on `receiver`, whose dereference is the part
// of type `type`: where `receiver`'s type has an operation for the step -- a
// run-time-sized array's own body answering where the element lies, as rustc's
// `Index::index` on a library container is a call of the container's method --
// the call of it, and otherwise the reference the step's call answers, the
// step being one of the type's layout.
auto ReferenceStepAnswer(
    const mir::CompilationUnit& unit, mir::Builder block, ReferenceStep step,
    mir::ExprId receiver, mir::TypeId type) -> mir::Expr {
  const mir::TypeId owner = block.Get(receiver).type;
  const support::BuiltinFn answers =
      mir::EntryOver(unit, step.call.entry, owner);
  if (!mir::OperationDeclarationOf(
           unit, mir::TypeOperationTarget{.type = owner, .answers = answers})
           .has_value()) {
    return ReferenceStepCall(unit, block, std::move(step), receiver, type);
  }
  // An element is named by a position, or by an associative array's index,
  // which the step states as a value of the index type.
  return *ContainerOperationCall(
      unit, block, answers, receiver, {step.call.arguments.front()},
      mir::BorrowedPointerTo(unit.types, type, step.mutability));
}

// The part a reference step reaches in `receiver`: the dereference of what
// the step answers, whose referent is `type`.
auto ReferencedPart(
    const mir::CompilationUnit& unit, mir::Builder block, ReferenceStep step,
    mir::ExprId receiver, mir::TypeId type) -> mir::Expr {
  return mir::MakeDerefExpr(
      block.Add(
          ReferenceStepAnswer(unit, block, std::move(step), receiver, type)),
      type);
}

// A position a walk over a path's positions reads at every number it builds
// from it, so the path was settled where it was named and the position
// computes nothing.
void RequireSettled(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId position) {
  if (!mir::EvaluatesNothing(unit, block.Body(), position)) {
    throw InternalError(
        "access path: a position a path names is read more than once, so the "
        "path is settled where it is named, and this one computes");
  }
}

// The positions the components of the product `within` before the one at
// `position` take, the first component's first.
auto PositionsBeforeComponent(
    const mir::CompilationUnit& unit, mir::TypeId within,
    base::ComponentIndex position) -> std::uint64_t {
  std::uint64_t before = 0;
  for (const mir::TypeId part :
       mir::ProductElements(unit, within)->first(position.value)) {
    before += mir::PositionCountOf(unit, part);
  }
  return before;
}

}  // namespace

auto BuildPositionWithin(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId position,
    mir::ExprId low, mir::ExprId end) -> mir::ExprId {
  const std::array within{
      BuildConditionNot(
          unit, block,
          BuildValueOperation(
              unit, block, support::UnknownItem::kHasUnknown, position, {},
              unit.builtins.machine_bool)),
      mir::BuildMachineIntComparison(
          unit, block, mir::BinaryOp::kGreaterEqual,
          BuildToInt64Call(unit, block, position), low),
      mir::BuildMachineIntComparison(
          unit, block, mir::BinaryOp::kLessThan,
          BuildToInt64Call(unit, block, position), end)};
  return AllHold(unit, block, within);
}

auto PositionOfStep(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId within,
    const DescentStep& step) -> std::expected<StepPosition, UnnumberedPart> {
  const auto literal = [&](std::uint64_t value) {
    return mir::BuildMachineCount(unit, block, value);
  };
  const auto known = [&](mir::ExprId position) {
    return BuildConditionNot(
        unit, block,
        BuildValueOperation(
            unit, block, support::UnknownItem::kHasUnknown, position, {},
            unit.builtins.machine_bool));
  };
  // `position` counted in parts of `count` positions each.
  const auto parts_of = [&](mir::ExprId position, std::uint64_t count) {
    return mir::BuildMachineIntBinary(
        unit, block, mir::BinaryOp::kMul,
        BuildToInt64Call(unit, block, position), literal(count));
  };
  using Moved = std::expected<StepPosition, UnnumberedPart>;
  return std::visit(
      Overloaded{
          [&](const StepToBits& bits) -> Moved {
            RequireSettled(unit, block, bits.start);
            return StepPosition{
                .offset = BuildToInt64Call(unit, block, bits.start),
                .names_a_part = known(bits.start)};
          },
          [&](const StepToElement& element) -> Moved {
            const auto* array =
                unit.types.Get(within).As<mir::UnpackedArrayType>();
            if (array == nullptr) {
              return std::unexpected(UnnumberedPart::kOfDynamicValue);
            }
            RequireSettled(unit, block, element.position);
            return StepPosition{
                .offset = parts_of(
                    element.position,
                    mir::PositionCountOf(unit, step.part_type)),
                .names_a_part = BuildPositionWithin(
                    unit, block, element.position,
                    mir::BuildMachineIntLiteral(unit, block, 0),
                    mir::BuildMachineIntLiteral(
                        unit, block, static_cast<std::int64_t>(array->count)))};
          },
          [&](const StepToWindow& window) -> Moved {
            const auto* array =
                unit.types.Get(within).As<mir::UnpackedArrayType>();
            if (array == nullptr) {
              return std::unexpected(UnnumberedPart::kOfDynamicValue);
            }
            RequireSettled(unit, block, window.start);
            return StepPosition{
                .offset = parts_of(
                    window.start,
                    mir::PositionCountOf(unit, array->element_type)),
                .names_a_part = known(window.start)};
          },
          [&](const StepToComponent& component) -> Moved {
            return StepPosition{
                .offset = literal(
                    PositionsBeforeComponent(unit, within, component.position)),
                .names_a_part = std::nullopt};
          },
          // Every member of an untagged union is a view of its storage from
          // the first position (LRM 7.3).
          [&](const StepToUnionMember&) -> Moved {
            return StepPosition{
                .offset = literal(0), .names_a_part = std::nullopt};
          },
          // Which member a tagged union holds is the whole value's tag, so a
          // member lies at no position of a fixed numbering (LRM 7.3.2).
          [](const StepToTaggedMember&) -> Moved {
            return std::unexpected(UnnumberedPart::kTaggedMember);
          },
          [](const StepToAssocElement&) -> Moved {
            return std::unexpected(UnnumberedPart::kOfDynamicValue);
          },
          [](const StepToCharacter&) -> Moved {
            return std::unexpected(UnnumberedPart::kOfDynamicValue);
          },
          [](const StepToQueueWindow&) -> Moved {
            return std::unexpected(UnnumberedPart::kOfDynamicValue);
          },
          // An array range is a dynamic array of the elements it names, which
          // the program counts (LRM 11.4.14.4).
          [](const StepToArrayRange&) -> Moved {
            return std::unexpected(UnnumberedPart::kOfDynamicValue);
          }},
      step.to);
}

namespace {

// Whether the first step `path` takes within the value its storage holds is to
// a part of the kind `Step`; such a step decides how a write lands on what the
// path names.
template <class Step>
auto FirstStepWithinIs(const AccessPath& path) -> bool {
  const std::span<const DescentStep> within = path.descent.WithinValue();
  return !within.empty() && std::holds_alternative<Step>(within.front().to);
}

// `steps` taken from `owner`.
auto PathFrom(PathOwner owner, std::span<const DescentStep> steps)
    -> AccessPath {
  AccessPath path{.owner = std::move(owner), .descent = {}};
  for (const DescentStep& step : steps) {
    path.descent.Append(step);
  }
  return path;
}

// The path `path` names before its step `steps`, with the same owner.
auto PrefixOf(const AccessPath& path, std::size_t steps) -> AccessPath {
  return PathFrom(path.owner, path.descent.Steps().first(steps));
}

}  // namespace

auto UnionStorage(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId receiver)
    -> mir::ExprId {
  const std::optional<mir::TypeId> storage =
      mir::UnionStorageOf(unit, block.Get(receiver).type);
  if (!storage.has_value()) {
    throw InternalError(
        "access path: a step to an untagged union's member is taken on a value "
        "that is no untagged union");
  }
  return block.Add(
      mir::MakeFieldAccessExpr(
          receiver,
          mir::ComponentFieldTarget{.position = base::ComponentIndex{0}},
          *storage));
}

auto StorageBitsFor(
    const mir::CompilationUnit& unit, mir::TypeId storage, mir::TypeId part)
    -> mir::TypeId {
  return mir::PackedVectorOf(
      unit.types, mir::PositionCountOf(unit, part),
      unit.types.Get(storage).Integral().state_kind);
}

namespace {

// The member of type `member` of the untagged union `receiver` is, or names:
// the value of its type the union's storage holds from the first position
// (LRM 7.3).
auto MemberRead(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId receiver,
    mir::TypeId member) -> mir::Expr {
  const mir::ExprId storage = UnionStorage(unit, block, receiver);
  const mir::TypeId bits =
      StorageBitsFor(unit, block.Get(storage).type, member);
  const mir::ExprId held = block.Read(
      block.Slice(storage, BuildConstantPosition(unit, block, 0), bits));
  return BuildFromPositions(unit, block, held, member);
}

// A window of elements read as a value of `window_type` (LRM 7.4.6, 7.10.1,
// 11.4.14.4): the array type's own body, handed the array, the positions
// bounding the window and the count it holds where the program computes one,
// each by reference.
auto WindowReadExpr(
    const mir::CompilationUnit& unit, mir::Builder block, WindowRead read,
    mir::ExprId receiver, mir::TypeId window_type) -> mir::Expr {
  std::vector<mir::ExprId> positions;
  positions.reserve(read.positions.size() + 1);
  for (const mir::ExprId position : read.positions) {
    positions.push_back(
        mir::Borrow(
            unit, block,
            ConvertToType(
                unit, block, position, mir::PositionType(unit.types))));
  }
  if (read.count.has_value()) {
    positions.push_back(mir::Borrow(unit, block, *read.count));
  }
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target =
                          mir::TypeOperationTarget{
                              .type = block.Get(receiver).type,
                              .answers = read.answers,
                              .arguments = std::move(read.type_arguments)},
                      .receiver = mir::Borrow(unit, block, receiver)},
              .arguments = std::move(positions)},
      .type = window_type};
}

// One step taken on `receiver` for `use`, answering `type`.
auto StepExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, StepUse use, mir::ExprId receiver,
    mir::TypeId type) -> mir::Expr {
  return std::visit(
      Overloaded{
          [&](const mir::FieldRef& field) {
            return mir::MakeFieldAccessExpr(receiver, field, type);
          },
          [&](const SliceStep& bits) {
            return block.SliceOf(receiver, bits.start, type, bits.required_tag);
          },
          [&](ReferenceStep reference) {
            return ReferencedPart(
                unit, block, std::move(reference), receiver, type);
          },
          [&](WindowRead read) {
            return WindowReadExpr(unit, block, std::move(read), receiver, type);
          },
          [&](StepCall call) {
            return mir::MakeBuiltinCall(
                unit, block.Body(), call.entry, receiver, call.part,
                std::move(call.type_arguments), std::move(call.arguments),
                type);
          },
          [&](MemberView) { return MemberRead(unit, block, receiver, type); }},
      StepTakenFor(step, use));
}

auto TakeStep(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, StepUse use, mir::ExprId receiver,
    mir::TypeId type) -> mir::ExprId {
  return block.Add(StepExpr(unit, block, step, use, receiver, type));
}

// A net's resolved cell is readable and observable, but no value gets into it
// this way at all: a net takes one only through a driver (LRM 6.5), and a net
// is not a variable, so it is neither a store destination nor a legal `ref`
// actual (LRM 13.5.2). A producer hands this the driver in the cell's place;
// arriving with the cell means it did not.
void RefuseNetCell(const mir::Type& place_ty) {
  if (place_ty.Driving().has_value()) {
    throw InternalError(
        "access path: a net's cell takes no value a write may put there; the "
        "destination is one of its drivers");
  }
}

// The owner, where it is a capability wrapper whose whole contents a store may
// replace by acting on the wrapper.
auto StoredWrapper(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const PathOwner& owner) -> std::optional<mir::ExprId> {
  return std::visit(
      Overloaded{
          [&](mir::ExprId place) -> std::optional<mir::ExprId> {
            const mir::Type& type = unit.types.Get(block.exprs.Get(place).type);
            if (!type.Defines(support::BuiltinFn::kSet)) {
              return std::nullopt;
            }
            return place;
          },
          [](const ObjectProperty&) -> std::optional<mir::ExprId> {
            return std::nullopt;
          }},
      owner);
}

// The node `id` of `from`, named again in `to`. Only a node that evaluates
// nothing can be: a name, a constant, or a place formed over those means the
// same wherever it is written, while a computation written again would run
// again.
auto NamedAgain(
    const mir::CompilationUnit& unit, const mir::Block& from, mir::Builder to,
    mir::ExprId id) -> mir::ExprId {
  const auto computes = []() -> mir::ExprData {
    throw InternalError(
        "access path: a settled path evaluates nothing, and this one holds a "
        "node that computes");
  };
  if (!mir::EvaluatesNothing(unit, from, id)) {
    computes();
  }
  const mir::Expr& node = from.exprs.Get(id);
  const auto again = [&](mir::ExprId operand) {
    return NamedAgain(unit, from, to, operand);
  };
  mir::ExprData data = std::visit(
      Overloaded{
          [](const mir::StringLiteral& e) -> mir::ExprData { return e; },
          [](const mir::NullLiteral& e) -> mir::ExprData { return e; },
          [](const mir::MachineBoolLiteral& e) -> mir::ExprData { return e; },
          [](const mir::MachineIntLiteral& e) -> mir::ExprData { return e; },
          [](const mir::FloatingLiteral& e) -> mir::ExprData { return e; },
          [](const mir::ReferenceExpr& e) -> mir::ExprData { return e; },
          [&](const mir::DerefExpr& e) -> mir::ExprData {
            return mir::DerefExpr{.pointer = again(e.pointer)};
          },
          [&](const mir::AddressOfExpr& e) -> mir::ExprData {
            return mir::AddressOfExpr{.operand = again(e.operand)};
          },
          [&](const mir::BorrowExpr& e) -> mir::ExprData {
            return mir::BorrowExpr{.operand = again(e.operand)};
          },
          [&](const mir::CopyExpr& e) -> mir::ExprData {
            return mir::CopyExpr{.place = again(e.place)};
          },
          [&](const mir::DiscriminantExpr& e) -> mir::ExprData {
            return mir::DiscriminantExpr{.tagged = again(e.tagged)};
          },
          [&](const mir::FieldAccessExpr& e) -> mir::ExprData {
            return mir::FieldAccessExpr{
                .receiver = again(e.receiver), .field = e.field};
          },
          [&](const mir::SliceExpr& e) -> mir::ExprData {
            return mir::SliceExpr{
                .receiver = again(e.receiver),
                .start = again(e.start),
                .required_tag = e.required_tag};
          },
          [&](const mir::IndexExpr& e) -> mir::ExprData {
            return mir::IndexExpr{
                .receiver = again(e.receiver), .index = again(e.index)};
          },
          [&](const mir::UnaryExpr&) { return computes(); },
          [&](const mir::BinaryExpr&) { return computes(); },
          [&](const mir::CastExpr&) { return computes(); },
          [&](const mir::ConditionalExpr&) { return computes(); },
          [&](const mir::BlockExpr&) { return computes(); },
          [&](const mir::AssignExpr&) { return computes(); },
          [&](const mir::CallExpr&) { return computes(); },
          [&](const mir::NewExpr&) { return computes(); },
          [&](const mir::MoveExpr&) { return computes(); },
          [&](const mir::ClosureExpr&) { return computes(); },
          [&](const mir::CompositeExpr&) { return computes(); },
          [&](const mir::TaggedUnionExpr&) { return computes(); },
          [&](const mir::AwaitExpr&) { return computes(); },
          [&](const mir::WaitExpr&) { return computes(); }},
      node.data);
  return to.Add(mir::Expr{.data = std::move(data), .type = node.type});
}

// The type of the value the last step of `path`, which takes at least one,
// selects within. Every step into a packed value names bits of that one vector
// (LRM 7.2.1), so where the steps at the end of the descent each enter a packed
// value, what the last of them selects within is the outermost of those.
auto ValueSelectedWithin(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const AccessPath& path) -> mir::TypeId {
  const auto stepped_into = [&](std::size_t step) {
    return step == 0 ? OwnerValueType(unit, block, path.owner)
                     : path.descent[step - 1].part_type;
  };
  std::size_t first = path.descent.size() - 1;
  while (first > 0 && unit.types.Get(stepped_into(first - 1)).IsIntegral()) {
    --first;
  }
  return stepped_into(first);
}

// Whether a step reaches storage a value of the part's type is laid out in: an
// element, an entry of an associative array, a component, or a tagged union's
// member, each one place a write lands on (LRM 7.2, 7.3.2, 7.4); which of them
// a reference may name is the separate question of storage identity. Bits, a
// window of elements and an array range are no one place, a character lies
// inside the string's own value, and an untagged union's member is a view of
// the union's storage.
auto ReachesStorage(const DescentStep& step) -> bool {
  return std::visit(
      Overloaded{
          [](const StepToElement&) { return true; },
          [](const StepToAssocElement&) { return true; },
          [](const StepToComponent&) { return true; },
          [](const StepToUnionMember&) { return false; },
          [](const StepToTaggedMember&) { return true; },
          [](const StepToBits&) { return false; },
          [](const StepToWindow&) { return false; },
          [](const StepToQueueWindow&) { return false; },
          [](const StepToArrayRange&) { return false; },
          [](const StepToCharacter&) { return false; }},
      step.to);
}

}  // namespace

Descent::Descent(std::initializer_list<DescentStep> steps) {
  for (const DescentStep& step : steps) {
    Append(step);
  }
}

void Descent::Append(DescentStep step) {
  if (storage_steps_ == steps_.size() && ReachesStorage(step)) {
    ++storage_steps_;
  }
  steps_.push_back(std::move(step));
}

auto DescendInto(AccessPath base, DescentStep step) -> AccessPath {
  base.descent.Append(std::move(step));
  return base;
}

auto OwnerPlace(const AccessPath& path) -> mir::ExprId {
  return std::visit(
      Overloaded{
          [](mir::ExprId place) { return place; },
          [](const ObjectProperty&) -> mir::ExprId {
            throw InternalError(
                "access path: this construct's owner is a place, and a "
                "property of an object reached it");
          }},
      path.owner);
}

auto OwnerValueType(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const PathOwner& owner) -> mir::TypeId {
  return std::visit(
      Overloaded{
          [&](mir::ExprId place) {
            const mir::TypeId owner_type = block.exprs.Get(place).type;
            return unit.types.Get(owner_type)
                .FindValueType()
                .value_or(owner_type);
          },
          [](const ObjectProperty& property) { return property.type; }},
      owner);
}

auto PathValueType(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const AccessPath& path) -> mir::TypeId {
  if (!path.descent.empty()) {
    return path.descent.back().part_type;
  }
  return OwnerValueType(unit, block, path.owner);
}

namespace {

// Where a write in progress that took every step of a path within itself ends:
// landed on the part those steps designate, which is then a place, or still
// the designation, which an operation of the value's own then writes through.
enum class WriteEnd : std::uint8_t { kLanded, kDesignated };

// What a write along `path` reaches, `end` saying how a write in progress
// that took every step within itself ends. `hold` answers what the steps are
// taken through for a write the path opens -- on a capability wrapper, or on
// an object for its property: the write itself, where it ends with the
// expression opening it, as a store's does, or what holds it for longer.
template <typename Hold>
auto ReachedForWrite(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, WriteEnd end, const Hold& hold) -> mir::ExprId {
  auto step = path.descent.begin();
  const auto from_place = [&](mir::ExprId owner) -> mir::ExprId {
    const mir::TypeId owner_type = block.Get(owner).type;
    const mir::Type& owner_ty = unit.types.Get(owner_type);
    RefuseNetCell(owner_ty);
    // What every part designated within the write is named with: what the
    // write reports to.
    mir::TypeId sink;
    mir::TypeId value;
    mir::ExprId designation;
    if (owner_ty.DereferenceReaches() ==
        support::DereferenceReaches::kLanding) {
      // A part a write already open designates: the path goes on within that
      // write.
      sink = owner_ty.Get<mir::LibraryType>().TypeArg(
          support::LibraryParam::kSink);
      value = owner_ty.ValueType();
      designation = owner;
    } else if (owner_ty.Defines(support::BuiltinFn::kOpenForWrite)) {
      // The write is opened on the wrapper, the whole of what the wrapper
      // holds is designated within it, and the steps the write takes within
      // itself designate their parts there before it lands.
      sink = mir::WriteSinkOf(unit.types, owner_type);
      value = owner_ty.ValueType();
      const mir::ExprId write = hold(block.Add(
          mir::Expr{
              .data =
                  mir::CallExpr{
                      .callee =
                          mir::Direct{
                              .target = support::BuiltinFn::kOpenForWrite,
                              .receiver = owner},
                      .arguments = {}},
              .type = mir::OpenWriteTo(unit.types, sink)}));
      designation = block.Add(
          mir::Expr{
              .data =
                  mir::CallExpr{
                      .callee =
                          mir::Direct{
                              .target = support::BuiltinFn::kDesignateWhole,
                              .receiver = write},
                      .arguments = {}},
              .type = mir::DesignationWithin(unit.types, sink, value)});
    } else {
      return owner;
    }
    // The write designates each storage the steps to storage reach, each one
    // place it can land on, so it knows what forming each one did and keeps no
    // more than the part it lands on. Any step within the value that storage
    // holds is taken on what the write lands on, or on the last designation
    // by an operation of the value's own.
    const auto within =
        path.descent.begin() +
        static_cast<std::ptrdiff_t>(path.descent.ToStorage().size());
    for (; step != within; ++step) {
      value = step->part_type;
      designation = TakeStep(
          unit, block, *step, StepUse::kDesignate, designation,
          mir::DesignationWithin(unit.types, sink, value));
    }
    if (step == path.descent.end()) {
      switch (end) {
        case WriteEnd::kLanded:
          break;
        case WriteEnd::kDesignated:
          return designation;
      }
    }
    return block.Add(mir::MakeDerefExpr(designation, value));
  };
  // A property is written through a write opened on its object alone, which
  // the object hears when the write ends; the property is reached through the
  // write.
  mir::ExprId reached = std::visit(
      Overloaded{
          from_place,
          [&](const ObjectProperty& owner) {
            return block.Add(PropertyStorage(
                unit, block, hold(OpenObjectWrite(unit, block, owner.object)),
                owner.property, owner.type));
          }},
      path.owner);
  for (; step != path.descent.end(); ++step) {
    reached =
        TakeStep(unit, block, *step, StepUse::kWrite, reached, step->part_type);
  }
  return reached;
}

// What the operation writing the trailing bits or window of elements of a path
// is taken on: the place the value they are part of lies in, or, where a write
// in progress designated that value, its designation, so the write hears what
// the operation moved.
auto WriteOperandOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, std::size_t steps) -> mir::ExprId {
  return ReachedForWrite(
      unit, block, PrefixOf(path, steps), WriteEnd::kDesignated,
      std::identity{});
}

// The part `path` names, reached for a read where it lies: what the owner
// holds, then each step as a read takes it. An owner designated within a write
// holds its part where the write lands.
auto PlaceForRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  mir::ExprId reached = std::visit(
      Overloaded{
          [&](mir::ExprId place) {
            const mir::Type& owner_ty = unit.types.Get(block.Get(place).type);
            const std::optional<support::DereferenceReaches> reaches =
                owner_ty.DereferenceReaches();
            if (!reaches.has_value()) {
              return place;
            }
            switch (*reaches) {
              case support::DereferenceReaches::kLanding:
                return block.Add(
                    mir::MakeDerefExpr(place, owner_ty.ValueType()));
              case support::DereferenceReaches::kStorage:
                return block.Add(block.WrapperContents(
                    unit.types, place, owner_ty.ValueType()));
              case support::DereferenceReaches::kWrittenObject:
                return place;
            }
            throw InternalError("access path: unknown dereference");
          },
          [&](const ObjectProperty& owner) {
            return block.Add(PropertyStorage(
                unit, block, owner.object, owner.property, owner.type));
          }},
      path.owner);
  for (const DescentStep& step : path.descent) {
    reached = block.Add(StepForRead(unit, block, step, reached));
  }
  return reached;
}

}  // namespace

auto PathPlace(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  return ReachedForWrite(unit, block, path, WriteEnd::kLanded, std::identity{});
}

namespace {

// A reference to the whole of what `owner` holds: the place itself, or, for a
// property, a step taken on its object.
auto OwnerReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const PathOwner& owner) -> mir::ExprId {
  return std::visit(
      Overloaded{
          [&](mir::ExprId place) {
            return BuildReferenceArg(unit, block, place, block.Get(place).type);
          },
          [&](const ObjectProperty& property) {
            return PropertyReference(
                unit, block, property.object, property.property, property.type);
          }},
      owner);
}

// The leasing step a call's binding takes where `step` reaches an element of a
// container sized while the program runs, named by how the step names the
// element; none for any other step. Such a container can let go of its
// elements while a call leases one: a queue's or an associative array's
// element, which a removal ends, or a dynamic array's elements, which a resize
// or an assignment replaces (LRM 13.5.2). A fixed-size array's elements live
// as long as the array does.
struct ElementLease {
  support::BuiltinFn entry;
  mir::ExprId coordinate;
};
auto ElementLeaseFor(const DescentStep& step, const mir::Type& container)
    -> std::optional<ElementLease> {
  if (!container.IsLibraryContainer()) {
    return std::nullopt;
  }
  return std::visit(
      Overloaded{
          [](const StepToElement& element) -> std::optional<ElementLease> {
            return ElementLease{
                .entry = support::BuiltinFn::kReferElementLeased,
                .coordinate = element.position};
          },
          [](const StepToAssocElement& element) -> std::optional<ElementLease> {
            return ElementLease{
                .entry = support::BuiltinFn::kAssocReferElementLeased,
                .coordinate = element.key};
          },
          [](const StepToBits&) -> std::optional<ElementLease> {
            return std::nullopt;
          },
          [](const StepToWindow&) -> std::optional<ElementLease> {
            return std::nullopt;
          },
          [](const StepToCharacter&) -> std::optional<ElementLease> {
            return std::nullopt;
          },
          [](const StepToQueueWindow&) -> std::optional<ElementLease> {
            return std::nullopt;
          },
          [](const StepToArrayRange&) -> std::optional<ElementLease> {
            return std::nullopt;
          },
          [](const StepToComponent&) -> std::optional<ElementLease> {
            return std::nullopt;
          },
          [](const StepToUnionMember&) -> std::optional<ElementLease> {
            return std::nullopt;
          },
          [](const StepToTaggedMember&) -> std::optional<ElementLease> {
            return std::nullopt;
          }},
      step.to);
}

// The reference to `pointee` the leased reference `leased` carries, which may
// write it where `mutability` says.
auto CarriedReference(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId leased,
    mir::TypeId pointee, support::Mutability mutability) -> mir::ExprId {
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kLeasedReference, leased,
          std::nullopt, {pointee}, {},
          mir::VariableReferenceTo(
              unit.types, support::LibraryDecl::kVariableReference, pointee,
              mutability)));
}

// Whether `reference`, a reference to storage, may write what it reaches.
auto MutabilityOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId reference)
    -> support::Mutability {
  return unit.types.Get(block.Get(reference).type)
      .Get<mir::LibraryType>()
      .MutabilityArg();
}

}  // namespace

auto LentStep(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId reference) -> mir::ExprId {
  return TakeStep(
      unit, block, step, StepUse::kLend, reference,
      mir::VariableReferenceTo(
          unit.types, support::LibraryDecl::kVariableReference, step.part_type,
          MutabilityOf(unit, block, reference)));
}

auto PathReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  RequireIdentity(path);
  mir::ExprId reference = OwnerReference(unit, block, path.owner);
  for (const DescentStep& step : path.descent.ToStorage()) {
    reference = LentStep(unit, block, step, reference);
  }
  return reference;
}

auto StorageOf(const AccessPath& path) -> AccessPath {
  return PathFrom(path.owner, path.descent.ToStorage());
}

auto PathBoundReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, const HoldLease& hold) -> mir::ExprId {
  RequireIdentity(path);
  const mir::TypeId leased =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kLeasedReference);
  const mir::ExprId owned = OwnerReference(unit, block, path.owner);
  mir::ExprId reference = std::visit(
      Overloaded{
          [&](mir::ExprId) { return owned; },
          // A handle grants every property of the object it reaches to be
          // written (LRM 8.4), so a reference to one may write it.
          [&](const ObjectProperty& property) {
            return CarriedReference(
                unit, block,
                hold(block.Add(
                    mir::MakeBuiltinCall(
                        unit, block.Body(), support::BuiltinFn::kLeaseObject,
                        std::nullopt, {owned}, leased))),
                property.type, support::Mutability::kMutable);
          }},
      path.owner);
  for (const DescentStep& step : path.descent.ToStorage()) {
    const mir::Type& container =
        unit.types.Get(unit.types.Get(block.Get(reference).type).ValueType());
    if (const std::optional<ElementLease> lease =
            ElementLeaseFor(step, container)) {
      reference = CarriedReference(
          unit, block,
          hold(block.Add(
              mir::MakeBuiltinCall(
                  unit, block.Body(), lease->entry, reference,
                  {lease->coordinate}, leased))),
          step.part_type, MutabilityOf(unit, block, reference));
    } else {
      reference = LentStep(unit, block, step, reference);
    }
  }
  return reference;
}

auto PathAsPlace(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  return PlaceForRead(unit, block, path);
}

auto PathAsPlaceExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::Expr {
  if (!path.descent.empty()) {
    const std::size_t last = path.descent.size() - 1;
    return StepForRead(
        unit, block, path.descent[last],
        PlaceForRead(unit, block, PrefixOf(path, last)));
  }
  return std::visit(
      Overloaded{
          [&](mir::ExprId) -> mir::Expr {
            throw InternalError(
                "access path: a path that is a place already built has no "
                "place still to build");
          },
          [&](const ObjectProperty& owner) -> mir::Expr {
            return PropertyStorage(
                unit, block, owner.object, owner.property, owner.type);
          }},
      path.owner);
}

auto PathValue(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  return block.AsValue(unit.types, PathAsPlace(unit, block, path));
}

auto StepForRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId receiver) -> mir::Expr {
  return StepExpr(unit, block, step, StepUse::kRead, receiver, step.part_type);
}

auto ElementReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId receiver) -> mir::Expr {
  StepTaken taken = StepTakenFor(step, StepUse::kRead);
  auto* element = std::get_if<ReferenceStep>(&taken);
  if (element == nullptr) {
    throw InternalError(
        "access path: a reference is answered by an element's read form, and "
        "this step reaches no element");
  }
  return ReferenceStepAnswer(
      unit, block, std::move(*element), receiver, step.part_type);
}

auto StepRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId receiver) -> mir::Expr {
  return block.AsValue(unit.types, StepForRead(unit, block, step, receiver));
}

auto PartSelectNaturalType(
    const mir::CompilationUnit& unit, mir::TypeId source_type,
    mir::TypeId part_type) -> mir::TypeId {
  const auto& source = unit.types.Get(source_type);
  const auto& part = unit.types.Get(part_type);
  if (!source.IsIntegral() || !part.IsIntegral()) {
    return part_type;
  }
  mir::IntegralType natural = part.Integral();
  natural.signedness = mir::Signedness::kUnsigned;
  natural.state_kind = source.Integral().state_kind;
  return unit.types.Intern(mir::Type{natural});
}

auto PathValueAsDeclared(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  // A path that descends nowhere reads the whole of what its owner holds,
  // which is a value of its own.
  if (path.descent.empty()) {
    return PathValue(unit, block, path);
  }
  const AccessPath into = PrefixOf(path, path.descent.size() - 1);
  DescentStep last = path.descent.back();
  const mir::TypeId declared = last.part_type;
  last.part_type = PartSelectNaturalType(
      unit, ValueSelectedWithin(unit, block.Body(), path), declared);
  const mir::ExprId receiver = PlaceForRead(unit, block, into);
  const mir::ExprId read = block.Add(StepRead(unit, block, last, receiver));
  return ConvertToType(unit, block, read, declared);
}

auto SettledPlace(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId place)
    -> mir::ExprId {
  mir::Builder block = frame.Builder();
  if (mir::EvaluatesNothing(unit, block.Body(), place)) {
    return place;
  }
  const mir::Expr node = block.Get(place);
  // A pointer or a reference a computation yields is a value, and holding it in
  // a local names the same object. Any other value a computation yields names
  // no storage a place could be formed over again, and no path is rooted at
  // one.
  const auto computed = [&]() -> mir::ExprId {
    const mir::Type& yielded = unit.types.Get(node.type);
    if (yielded.Is<mir::PointerType>() || yielded.Is<mir::ReferenceType>()) {
      return EvaluatedOnce(frame, place);
    }
    throw InternalError(
        "access path: a place named at more than one point is a name, or a "
        "field or a dereference over what it is reached through, and this one "
        "is a value a computation yields");
  };
  return std::visit(
      Overloaded{
          [&](const mir::FieldAccessExpr& field) -> mir::ExprId {
            return block.Add(
                mir::MakeFieldAccessExpr(
                    SettledPlace(unit, frame, field.receiver), field.field,
                    node.type));
          },
          // Where the bits start is a value, held once as any operand a
          // place named again reaches through.
          [&](const mir::SliceExpr& slice) -> mir::ExprId {
            return block.Add(
                mir::MakeSliceExpr(
                    SettledPlace(unit, frame, slice.receiver),
                    EvaluatedOnce(frame, slice.start), node.type,
                    slice.required_tag));
          },
          [&](const mir::IndexExpr& element) -> mir::ExprId {
            return block.Add(
                mir::MakeIndexExpr(
                    SettledPlace(unit, frame, element.receiver),
                    EvaluatedOnce(frame, element.index), node.type));
          },
          [&](const mir::DerefExpr& deref) -> mir::ExprId {
            const mir::TypeId reached_through = block.Get(deref.pointer).type;
            // A capability wrapper is storage, so what it is reached through
            // is settled and the wrapper stays where it is; a place designated
            // within a write is no value to copy, and is held itself; a
            // pointer or a handle is a value, and holding it in a local names
            // the same object.
            const std::optional<support::DereferenceReaches> reaches =
                unit.types.Get(reached_through).DereferenceReaches();
            if (reaches.has_value()) {
              switch (*reaches) {
                case support::DereferenceReaches::kStorage:
                  return block.Add(
                      mir::MakeDerefExpr(
                          SettledPlace(unit, frame, deref.pointer), node.type));
                case support::DereferenceReaches::kLanding:
                  return block.Add(
                      mir::MakeDerefExpr(
                          mir::EvaluatesNothing(
                              unit, block.Body(), deref.pointer)
                              ? deref.pointer
                              : MaterializedTemporary(frame, deref.pointer),
                          node.type));
                case support::DereferenceReaches::kWrittenObject:
                  break;
              }
            }
            // Reaching an object through a class handle opens the handle,
            // which can fail the design, so it is opened once, into a pointer
            // to the object, while a share of the handle keeps the object.
            if (mir::HandleReached(unit.types, block.Body(), node)
                    .has_value()) {
              return BuildObjectDeref(
                  unit, block,
                  EvaluatedOnce(
                      frame,
                      BuildObjectPointer(
                          unit, block, EvaluatedOnce(frame, deref.pointer))));
            }
            return block.Add(
                mir::MakeDerefExpr(
                    EvaluatedOnce(frame, deref.pointer), node.type));
          },
          [&](const mir::StringLiteral&) { return computed(); },
          [&](const mir::NullLiteral&) { return computed(); },
          [&](const mir::MachineBoolLiteral&) { return computed(); },
          [&](const mir::MachineIntLiteral&) { return computed(); },
          [&](const mir::FloatingLiteral&) { return computed(); },
          [&](const mir::ReferenceExpr&) { return computed(); },
          [&](const mir::AddressOfExpr&) { return computed(); },
          [&](const mir::BorrowExpr&) { return computed(); },
          [&](const mir::CopyExpr&) { return computed(); },
          [&](const mir::DiscriminantExpr&) { return computed(); },
          [&](const mir::UnaryExpr&) { return computed(); },
          [&](const mir::BinaryExpr&) { return computed(); },
          [&](const mir::CastExpr&) { return computed(); },
          [&](const mir::ConditionalExpr&) { return computed(); },
          [&](const mir::BlockExpr&) { return computed(); },
          [&](const mir::AssignExpr&) { return computed(); },
          [&](const mir::CallExpr&) { return computed(); },
          [&](const mir::NewExpr&) { return computed(); },
          [&](const mir::MoveExpr&) { return computed(); },
          [&](const mir::ClosureExpr&) { return computed(); },
          [&](const mir::CompositeExpr&) { return computed(); },
          [&](const mir::TaggedUnionExpr&) { return computed(); },
          [&](const mir::AwaitExpr&) { return computed(); },
          [&](const mir::WaitExpr&) { return computed(); }},
      node.data);
}

auto SettledOwner(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const PathOwner& owner) -> PathOwner {
  return std::visit(
      Overloaded{
          [&](mir::ExprId place) -> PathOwner {
            return SettledPlace(unit, frame, place);
          },
          [&](const ObjectProperty& property) -> PathOwner {
            return ObjectProperty{
                .object = EvaluatedOnce(frame, property.object),
                .property = property.property,
                .type = property.type};
          }},
      owner);
}

auto Settled(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath path)
    -> AccessPath {
  path.owner = SettledOwner(unit, frame, path.owner);
  path.descent.ForEachOperand(
      [&](mir::ExprId& operand) { operand = EvaluatedOnce(frame, operand); });
  return path;
}

auto SettledForRead(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath path)
    -> SettledPath {
  AccessPath settled = Settled(unit, frame, std::move(path));
  return SettledPath{
      .named_in = frame.current_block,
      .owner = settled.owner,
      .descent = std::move(settled.descent)};
}

auto NamedIn(
    const mir::CompilationUnit& unit, const SettledPath& settled,
    mir::Builder to) -> AccessPath {
  const mir::Block& from = *settled.named_in;
  AccessPath path{.owner = settled.owner, .descent = settled.descent};
  // Naming a node again reads it out of one pool while adding to the other, so
  // the two are different pools; a path already named in `to` is the answer.
  if (&from == &to.Body()) {
    return path;
  }
  const auto again = [&](mir::ExprId id) {
    return NamedAgain(unit, from, to, id);
  };
  path.owner = std::visit(
      Overloaded{
          [&](mir::ExprId place) -> PathOwner { return again(place); },
          [&](const ObjectProperty& property) -> PathOwner {
            return ObjectProperty{
                .object = again(property.object),
                .property = property.property,
                .type = property.type};
          }},
      path.owner);
  path.descent.ForEachOperand([&](mir::ExprId& operand) {
    operand = NamedAgain(unit, from, to, operand);
  });
  return path;
}

auto ReachesUnionMember(const AccessPath& path) -> bool {
  return FirstStepWithinIs<StepToUnionMember>(path);
}

auto LendableSteps(const AccessPath& path) -> std::size_t {
  const std::span<const DescentStep> storage = path.descent.ToStorage();
  return static_cast<std::size_t>(
      std::ranges::find_if_not(storage, LentByAReference) - storage.begin());
}

auto ChangedInPlace(const AccessPath& path) -> bool {
  return path.descent.WithinValue().empty();
}

auto ReadThenWrite(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath place)
    -> ReadThenWritten {
  AccessPath settled = Settled(unit, frame, std::move(place));
  const mir::ExprId incoming =
      PathValueAsDeclared(unit, frame.Builder(), settled);
  return ReadThenWritten{.place = std::move(settled), .incoming = incoming};
}

auto ReadModifyWrite(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath place)
    -> ReadThenWritten {
  // A place is reached by naming it, so where no step reaches storage nothing
  // is computed to reach the part and nothing is held: it is read where it
  // lies and written as an assignment of it writes it. A step to storage
  // evaluates a position and may make an entry (LRM 7.8.7), and a property is
  // reached through a write opened on its object.
  const bool reaching_computes =
      !place.descent.ToStorage().empty() ||
      std::visit(
          Overloaded{
              [](mir::ExprId) { return false; },
              [](const ObjectProperty&) { return true; }},
          place.owner);
  if (!reaching_computes) {
    return ReadThenWrite(unit, frame, std::move(place));
  }
  mir::Builder block = frame.Builder();
  AccessPath settled = Settled(unit, frame, std::move(place));
  // The access is begun by reaching the part as a write does, which makes an
  // entry it names (LRM 7.8.7), through every step to storage, each of which a
  // write designates within itself. A write that opens is held by a local of
  // the evaluation, whose end is where it reports.
  const auto held_by_a_local = [&](mir::ExprId opened) {
    return MaterializedTemporary(frame, opened);
  };
  const mir::ExprId reached = ReachedForWrite(
      unit, block, StorageOf(settled), WriteEnd::kDesignated, held_by_a_local);
  // What was reached is held as well: a designation by a local, since a
  // backend may judge at its end whether the write landed, so it outlives the
  // store through it; a place by whatever reaching it computed.
  const mir::ExprId held =
      unit.types.Get(block.Get(reached).type).DereferenceReaches() ==
              support::DereferenceReaches::kLanding
          ? MaterializedTemporary(frame, reached)
          : SettledPlace(unit, frame, reached);
  // Nothing of the design runs within the access, so what the part holds is
  // read where it lies, the entry now there, and nothing is landed on for it.
  const mir::ExprId incoming = PathValueAsDeclared(unit, block, settled);
  return ReadThenWritten{
      .place = PathFrom(held, settled.descent.WithinValue()),
      .incoming = incoming};
}

auto PositionsWithinNet(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AccessPath& path) -> PositionsOfPart {
  std::expected<PositionsOfPart, UnnumberedPart> named =
      PositionsNamedBy(unit, frame, path);
  if (!named) {
    throw InternalError(
        "a part of a net lies at no position, though a net's type numbers "
        "every part of it");
  }
  return *named;
}

namespace {

// The positions `steps` name within a value of type `within`, numbered part
// by part as `PositionsNamedBy` says.
auto PositionsAlong(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::TypeId within, std::span<const DescentStep> steps)
    -> std::expected<PositionsOfPart, UnnumberedPart> {
  mir::Builder block = frame.Builder();
  // Each number is held once and read wherever it is used, since a computing
  // node is evaluated at every place that reaches it.
  const auto held = [&](mir::ExprId value) {
    return EvaluatedOnce(frame, value);
  };
  const auto positions_of = [&](mir::TypeId type) {
    return mir::BuildMachineCount(
        unit, block, mir::PositionCountOf(unit, type));
  };
  const auto plus = [&](mir::ExprId lhs, mir::ExprId rhs) {
    return mir::BuildMachineIntBinary(
        unit, block, mir::BinaryOp::kAdd, lhs, rhs);
  };
  mir::ExprId first = mir::BuildMachineCount(unit, block, 0);
  // The positions the part reached so far may land in: those inside every part
  // a step reaches, which a select's position may leave (LRM 7.4.6, 11.5.1).
  mir::ExprId low = first;
  mir::ExprId high = positions_of(within);
  std::vector<mir::ExprId> conditions;
  for (const DescentStep& step : steps) {
    const std::expected<StepPosition, UnnumberedPart> moved =
        PositionOfStep(unit, block, within, step);
    if (!moved) return std::unexpected(moved.error());
    first = held(plus(first, moved->offset));
    const mir::ExprId end = held(plus(first, positions_of(step.part_type)));
    low = held(mir::BuildMachineIntMax(unit, block, low, first));
    high = held(mir::BuildMachineIntMin(unit, block, high, end));
    if (moved->names_a_part.has_value()) {
      conditions.push_back(*moved->names_a_part);
    }
    within = step.part_type;
  }
  // The part reaches the positions the window keeps, and none where a step
  // names no part or the window keeps none.
  const mir::ExprId width = held(
      mir::BuildMachineIntBinary(unit, block, mir::BinaryOp::kSub, high, low));
  const mir::ExprId none = mir::BuildMachineCount(unit, block, 0);
  conditions.push_back(
      mir::BuildMachineIntComparison(
          unit, block, mir::BinaryOp::kGreaterThan, width, none));
  const mir::ExprId reaches = held(AllHold(unit, block, conditions));
  return PositionsOfPart{
      .first = first,
      .count = mir::PositionCountOf(unit, within),
      .reached_first =
          mir::BuildMachineIntConditional(unit, block, reaches, low, none),
      .reached_count =
          mir::BuildMachineIntConditional(unit, block, reaches, width, none)};
}

}  // namespace

auto PositionsNamedBy(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AccessPath& path) -> std::expected<PositionsOfPart, UnnumberedPart> {
  return PositionsAlong(
      unit, frame, OwnerValueType(unit, frame.Builder().Body(), path.owner),
      path.descent.Steps());
}

auto PositionsWithinStorage(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AccessPath& path) -> std::expected<PositionsOfPart, UnnumberedPart> {
  return PositionsAlong(
      unit, frame, PathValueType(unit, frame.Builder().Body(), StorageOf(path)),
      path.descent.WithinValue());
}

auto WatchedStepOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step) -> std::optional<mir::ExprId> {
  // A step to one part: what kind of part it selects and the number it
  // selects it by, none for an entry of an associative array, which has no
  // position (LRM 7.8).
  struct SelectedPart {
    support::PartStep kind;
    std::optional<mir::ExprId> number;
  };
  const std::optional<SelectedPart> selected = std::visit(
      Overloaded{
          [&](const StepToElement& element) -> std::optional<SelectedPart> {
            return SelectedPart{
                .kind = support::PartStep::kElement,
                .number = BuildToInt64Call(unit, block, element.position)};
          },
          [&](const StepToCharacter& character) -> std::optional<SelectedPart> {
            return SelectedPart{
                .kind = support::PartStep::kCharacter,
                .number = BuildToInt64Call(unit, block, character.position)};
          },
          [&](const StepToComponent& component) -> std::optional<SelectedPart> {
            return SelectedPart{
                .kind = support::PartStep::kComponent,
                .number = mir::BuildMachineIntLiteral(
                    unit, block, component.position.value)};
          },
          // A member of an untagged union is a view of the whole union's
          // storage, which is what a write through it changes.
          [](const StepToUnionMember&) -> std::optional<SelectedPart> {
            return std::nullopt;
          },
          [&](const StepToTaggedMember& member) -> std::optional<SelectedPart> {
            return SelectedPart{
                .kind = support::PartStep::kTaggedMember,
                .number = mir::BuildMachineIntLiteral(
                    unit, block, member.position.value)};
          },
          [](const StepToAssocElement&) -> std::optional<SelectedPart> {
            return SelectedPart{
                .kind = support::PartStep::kAssocElement,
                .number = std::nullopt};
          },
          [](const StepToBits&) -> std::optional<SelectedPart> {
            return std::nullopt;
          },
          [](const StepToWindow&) -> std::optional<SelectedPart> {
            return std::nullopt;
          },
          [](const StepToQueueWindow&) -> std::optional<SelectedPart> {
            return std::nullopt;
          },
          [](const StepToArrayRange&) -> std::optional<SelectedPart> {
            return std::nullopt;
          }},
      step.to);
  if (!selected.has_value() || !support::FollowingOf(selected->kind).watched) {
    return std::nullopt;
  }
  return selected->number;
}

namespace {

// Whether each of `steps`, taken from a value of type `within`, selects a part
// that type states, so a write along them is told as the part it reaches.
auto PartsStatedAlong(
    const mir::CompilationUnit& unit, mir::TypeId within,
    std::span<const DescentStep> steps) -> bool {
  for (const DescentStep& step : steps) {
    const bool fixed_array =
        unit.types.Get(within).As<mir::UnpackedArrayType>() != nullptr;
    const bool stated = std::visit(
        Overloaded{
            [&](const StepToElement&) { return fixed_array; },
            [&](const StepToWindow&) { return fixed_array; },
            [](const StepToComponent&) { return true; },
            [](const StepToBits&) { return true; },
            [](const StepToCharacter&) { return false; },
            [](const StepToUnionMember&) { return false; },
            [](const StepToTaggedMember&) { return false; },
            [](const StepToAssocElement&) { return false; },
            [](const StepToQueueWindow&) { return false; },
            [](const StepToArrayRange&) { return false; }},
        step.to);
    if (!stated) {
      return false;
    }
    within = step.part_type;
  }
  return true;
}

// The part `path` names as a wait watches it, before saying whether a write
// tells its change.
auto WatchedStepsOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> WatchedPart {
  WatchedPart named;
  // Each step to storage by its number, where a wait's path names it; one no
  // such path names leaves the part the larger one the steps before it reach.
  for (const DescentStep& step : path.descent.ToStorage()) {
    const std::optional<mir::ExprId> number = WatchedStepOf(unit, block, step);
    if (!number.has_value()) {
      named.inexact = true;
      return named;
    }
    named.steps.push_back(*number);
  }
  std::span<const DescentStep> within = path.descent.WithinValue();
  // A character lies within the string's value, and a wait's path still
  // names it by its number.
  if (!within.empty() &&
      std::holds_alternative<StepToCharacter>(within.front().to)) {
    named.steps.push_back(*WatchedStepOf(unit, block, within.front()));
    within = within.subspan(1);
  }
  if (within.empty()) {
    return named;
  }
  // A window ending the path is those elements of the array the steps reach
  // (LRM 7.4.6).
  if (const auto* window = std::get_if<StepToWindow>(&within.front().to);
      window != nullptr && within.size() == 1) {
    named.run = PositionRun{
        .first = window->start,
        .count = unit.types.Get(within.front().part_type)
                     .Get<mir::UnpackedArrayType>()
                     .Size()};
    return named;
  }
  // What is left names bits of the packed value reached, each step from the
  // start of the one before it, or goes on in a way no name follows.
  mir::ExprId first = BuildConstantPosition(unit, block, 0);
  for (const DescentStep& step : within) {
    const auto* bits = std::get_if<StepToBits>(&step.to);
    if (bits == nullptr) {
      named.inexact = true;
      return named;
    }
    first = BuildPositionSum(unit, block, first, bits->start);
  }
  const mir::TypeId part = PathValueType(unit, block.Body(), path);
  named.run = PositionRun{
      .first = first, .count = unit.types.Get(part).Integral().bit_width};
  return named;
}

}  // namespace

auto WatchedPartOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> WatchedPart {
  WatchedPart named = WatchedStepsOf(unit, block, path);
  named.change_told = !named.inexact &&
                      PartsStatedAlong(
                          unit, OwnerValueType(unit, block.Body(), path.owner),
                          path.descent.Steps());
  return named;
}

namespace {

// A write through the character the path's first step within its storage's
// value reaches: the string's `putc`, the write indexing a string is defined
// as (LRM Table 6-9, 6.16.2), putting `value`, or where the write names bits of
// the character (LRM 11.5.1), the character the string holds with those bits
// replaced. That reads the path before the write lands, which is why such a
// path evaluates nothing of its own.
auto PutCharacterExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId value) -> mir::Expr {
  const AccessPath string = StorageOf(path);
  const std::span<const DescentStep> within = path.descent.WithinValue();
  const auto& character = std::get<StepToCharacter>(within.front().to);
  mir::ExprId put = value;
  // A character is a `byte`, so what follows it in a write names its bits,
  // once.
  if (within.size() > 1) {
    const auto* bits = std::get_if<StepToBits>(&within[1].to);
    if (bits == nullptr || within.size() > 2) {
      throw InternalError(
          "access path: a character is a byte, so a write names its bits "
          "once or not at all, and this descent takes another step");
    }
    const mir::ExprId held = block.AsValue(
        unit.types,
        PlaceForRead(unit, block, DescendInto(string, within.front())));
    put = block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), support::BuiltinFn::kWithSlice, std::nullopt,
            {held, bits->start, value}, block.Get(held).type));
  }
  return mir::MakeBuiltinCall(
      unit, block.Body(), support::BuiltinFn::kPutc,
      ReachedForWrite(unit, block, string, WriteEnd::kLanded, std::identity{}),
      {character.position, put}, unit.builtins.void_type);
}

// LRM 7.6, 7.10.1, 11.4.14.4: `value` written over a window of the array
// `written` reaches: the array type's own window write, `answers` at
// `type_arguments`, handed the array, the positions bounding the window, the
// count of elements it holds where the program computes one, and the value,
// each by reference, answering the positions of the elements it changed. On
// the array's designation within a write in progress it is called on the
// designation, which stands for the array and tells the write that answer.
auto WindowWriteExpr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId written,
    support::BuiltinFn answers, std::vector<mir::TypeId> type_arguments,
    const std::vector<mir::ExprId>& positions, std::optional<mir::ExprId> count,
    mir::ExprId value) -> mir::Expr {
  std::vector<mir::ExprId> arguments;
  arguments.reserve(positions.size() + 2);
  for (const mir::ExprId position : positions) {
    arguments.push_back(
        mir::Borrow(
            unit, block,
            ConvertToType(
                unit, block, position, mir::PositionType(unit.types))));
  }
  if (count.has_value()) {
    arguments.push_back(mir::Borrow(unit, block, *count));
  }
  arguments.push_back(mir::Borrow(unit, block, value));
  const mir::TypeId reached = block.Get(written).type;
  const mir::Type& reached_type = unit.types.Get(reached);
  const bool designated = reached_type.DereferenceReaches() ==
                          support::DereferenceReaches::kLanding;
  const mir::ExprId receiver =
      designated
          ? written
          : block.Add(
                mir::Expr{
                    .data = mir::BorrowExpr{.operand = written},
                    .type = unit.types.Intern(
                        mir::Type{mir::ReferenceType{
                            .referent = reached,
                            .mutability = support::Mutability::kMutable}})});
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target =
                          mir::TypeOperationTarget{
                              .type = designated ? reached_type.ValueType()
                                                 : reached,
                              .answers = answers,
                              .arguments = std::move(type_arguments)},
                      .receiver = receiver},
              .arguments = std::move(arguments)},
      .type = mir::ChangedRangeType(unit.types)};
}

// A write of `value` into the window of elements `path` ends in: the
// container's own window write, the window being several elements rather than
// one storage (LRM 7.4.6, 7.6) -- an array's from where it starts, as many as
// the value holds, a queue's between the two positions it clamps (LRM 7.10.1),
// and an array range's from where it starts, as many as the program counts
// (LRM 11.4.14.4). Absent where the path ends in no window.
auto AssignWindowExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId value) -> std::optional<mir::Expr> {
  if (path.descent.empty()) {
    return std::nullopt;
  }
  const auto written = [&] {
    return WriteOperandOf(unit, block, path, path.descent.size() - 1);
  };
  using Write = std::optional<mir::Expr>;
  return std::visit(
      Overloaded{
          [&](const StepToWindow& window) -> Write {
            return WindowWriteExpr(
                unit, block, written(), support::BuiltinFn::kAssignElementSlice,
                {block.Get(value).type}, {window.start}, std::nullopt, value);
          },
          [&](const StepToQueueWindow& window) -> Write {
            return WindowWriteExpr(
                unit, block, written(), support::BuiltinFn::kAssignQueueSlice,
                {}, {window.lowest, window.highest}, std::nullopt, value);
          },
          [&](const StepToArrayRange& range) -> Write {
            return WindowWriteExpr(
                unit, block, written(), support::BuiltinFn::kAssignArrayRange,
                {}, {range.start}, range.count, value);
          },
          [](const StepToBits&) -> Write { return std::nullopt; },
          [](const StepToElement&) -> Write { return std::nullopt; },
          [](const StepToAssocElement&) -> Write { return std::nullopt; },
          [](const StepToCharacter&) -> Write { return std::nullopt; },
          [](const StepToComponent&) -> Write { return std::nullopt; },
          [](const StepToUnionMember&) -> Write { return std::nullopt; },
          [](const StepToTaggedMember&) -> Write { return std::nullopt; }},
      path.descent.back().to);
}

// A write of `value` into the bits `path` names within its storage's value:
// each a slice of what is before it -- the place that storage is, or a write
// in progress designating it, of which the bits are a step as an element
// designated within the write is, so the write hears which of them move --
// and an assignment to the last (LRM 11.5.1), as a part-select on the left of
// an assignment is one place.
auto StoreBitsExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId value) -> mir::Expr {
  mir::ExprId place = ReachedForWrite(
      unit, block, StorageOf(path), WriteEnd::kDesignated, std::identity{});
  for (const DescentStep& step : path.descent.WithinValue()) {
    const auto& bits = std::get<StepToBits>(step.to);
    place = block.Add(
        mir::MakeSliceExpr(
            place, bits.start, step.part_type, bits.required_tag));
  }
  return mir::MakeAssignExpr(unit.builtins, place, value);
}

// `first`, a machine integer, as a position bits start at.
auto PositionFrom(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId first)
    -> mir::ExprId {
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kIntegralFromInt,
          std::nullopt, {first}, mir::PositionType(unit.types)));
}

// The bits within `place`, an untagged union's storage or bits of it, of the
// member `step` takes of the tagged union of type `tagged` lying there from
// the machine integer position `first`: the union's own bits, laid out as a
// packed tagged union is, and the member's within them from the first, there
// only while the tag above them names it (LRM 7.3.2, 11.9).
auto TaggedMemberBits(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId place,
    mir::ExprId first, mir::TypeId tagged, const DescentStep& step)
    -> mir::ExprId {
  const mir::TypeId storage = block.Get(place).type;
  const mir::ExprId union_bits = block.Add(
      mir::MakeSliceExpr(
          place, PositionFrom(unit, block, first),
          StorageBitsFor(unit, storage, tagged)));
  const std::uint64_t tag_positions =
      mir::TagPositionCountOf(mir::OverlaidMembers(unit, tagged)->size());
  const std::optional<mir::TagInBits> required_tag =
      tag_positions == 0
          ? std::nullopt
          : std::optional{mir::TagInBits{
                .tag_bits = static_cast<std::uint32_t>(tag_positions),
                .member = std::get<StepToTaggedMember>(step.to).position}};
  return block.Add(
      mir::MakeSliceExpr(
          union_bits, BuildConstantPosition(unit, block, 0),
          StorageBitsFor(unit, storage, step.part_type), required_tag));
}

// Where among a union's storage a write landing below the member `steps` begin
// with reaches: the place its positions are counted in -- the storage, or the
// bits of a tagged union's member laid out there -- the first position within
// it, as a machine integer, the part it lands on, and the step from which what
// is left selects within that part -- bits of it, or a window of its elements.
struct StorageReached {
  mir::ExprId place{};
  mir::ExprId first{};
  mir::TypeId part_type{};
  std::size_t bits_from = 0;
};

// Each step moves the write's first position as it moves a part's anywhere
// (LRM 6.7.1), and a tagged union's member is bits of the union's own, which
// the positions below it are then counted in. An index naming no element moves
// the write past the place its positions are counted in, where it lands on no
// position, as a write of such an element writes nothing (LRM 7.4.5). The
// path's operands below a union's member were settled where the path was
// named, so each is read here as often as the position needs it.
auto StorageReachedBelow(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId storage,
    std::span<const DescentStep> steps) -> StorageReached {
  mir::ExprId place = storage;
  mir::TypeId within = steps.front().part_type;
  mir::ExprId first = mir::BuildMachineIntLiteral(unit, block, 0);
  std::size_t step = 1;
  for (; step < steps.size(); ++step) {
    const DescentStep& taken = steps[step];
    if (std::holds_alternative<StepToBits>(taken.to) ||
        std::holds_alternative<StepToWindow>(taken.to)) {
      break;
    }
    const std::expected<StepPosition, UnnumberedPart> moved =
        PositionOfStep(unit, block, within, taken);
    if (!moved) {
      switch (moved.error()) {
        case UnnumberedPart::kTaggedMember:
          place = TaggedMemberBits(unit, block, place, first, within, taken);
          first = mir::BuildMachineIntLiteral(unit, block, 0);
          within = taken.part_type;
          continue;
        case UnnumberedPart::kOfDynamicValue:
          throw InternalError(
              "access path: a member of an untagged union holds only parts its "
              "type numbers (LRM 7.3)");
      }
      throw InternalError("access path: unknown unnumbered part");
    }
    within = taken.part_type;
    first = mir::BuildMachineIntBinary(
        unit, block, mir::BinaryOp::kAdd, first, moved->offset);
    if (moved->names_a_part.has_value()) {
      first = mir::BuildMachineIntConditional(
          unit, block, *moved->names_a_part, first,
          mir::BuildMachineCount(
              unit, block, mir::PositionCountOf(unit, block.Get(place).type)));
    }
  }
  return StorageReached{
      .place = place, .first = first, .part_type = within, .bits_from = step};
}

// A write of `value` landing on the member of an untagged union `path` first
// steps into within its storage's value, or below it: the member is a view of
// the union's storage, so
// the write replaces the storage's positions the part it lands on takes, a
// slice of the storage, and a write of bits of that part, or of a window of its
// elements, is a slice of that slice (LRM 7.3, 11.5.1). A window
// lying partly outside its array then writes the elements it names that are
// there, as a window of an array lying anywhere does, and one at an unknown
// index writes none. What a write in progress hears is the union's change.
auto StoreIntoUnionStorage(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId value) -> mir::Expr {
  const mir::ExprId storage = UnionStorage(
      unit, block,
      ReachedForWrite(
          unit, block, StorageOf(path), WriteEnd::kLanded, std::identity{}));
  const mir::TypeId storage_type = block.Get(storage).type;
  const std::span<const DescentStep> within = path.descent.WithinValue();
  const StorageReached reached =
      StorageReachedBelow(unit, block, storage, within);
  const mir::TypeId part_bits =
      StorageBitsFor(unit, storage_type, reached.part_type);
  mir::ExprId place = block.Add(
      mir::MakeSliceExpr(
          reached.place, PositionFrom(unit, block, reached.first), part_bits));
  mir::TypeId landed_bits = part_bits;
  bool lands_on_bits = false;
  for (const DescentStep& step : within.subspan(reached.bits_from)) {
    // A window of elements stands at its first element's positions, each
    // element taking as many as its type has.
    const auto* window = std::get_if<StepToWindow>(&step.to);
    const mir::TypeId position = mir::PositionType(unit.types);
    const mir::ExprId start =
        window == nullptr
            ? std::get<StepToBits>(step.to).start
            : block.Add(
                  mir::MakeBinary(
                      unit, block.Body(), mir::BinaryOp::kMul,
                      ConvertToType(unit, block, window->start, position),
                      BuildConstantPosition(
                          unit, block,
                          static_cast<std::int64_t>(mir::PositionCountOf(
                              unit, *unit.types.Get(step.part_type)
                                         .ContainerElementType()))),
                      position));
    const mir::TypeId bits =
        window == nullptr ? step.part_type
                          : StorageBitsFor(unit, storage_type, step.part_type);
    place = block.Add(mir::MakeSliceExpr(place, start, bits));
    landed_bits = bits;
    lands_on_bits = window == nullptr;
  }
  const mir::ExprId written =
      lands_on_bits ? value : BuildToPositions(unit, block, value, landed_bits);
  return mir::MakeAssignExpr(unit.builtins, place, written);
}

// A write of `value` into the elements an array range names, where the array
// lies in a union's storage and so is no storage of its own to be written in
// place (LRM 7.3, 11.4.14.4): the array as it holds when the write lands, with
// those elements replaced, written over the whole array.
auto StoreArrayRangeIntoUnionStorage(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, const StepToArrayRange& range, mir::ExprId value)
    -> mir::Expr {
  const AccessPath array = PrefixOf(path, path.descent.size() - 1);
  const mir::ExprId held = PathValue(unit, block, array);
  const mir::TypeId array_type = block.Get(held).type;
  const mir::ExprId replaced =
      block.Add(
          mir::Expr{
              .data =
                  mir::CallExpr{
                      .callee =
                          mir::Direct{
                              .target =
                                  mir::TypeOperationTarget{
                                      .type = array_type,
                                      .answers =
                                          support::BuiltinFn::kWithArrayRange},
                              .receiver = mir::Borrow(unit, block, held)},
                      .arguments =
                          {mir::Borrow(
                               unit, block,
                               ConvertToType(
                                   unit, block, range.start,
                                   mir::PositionType(unit.types))),
                           mir::Borrow(unit, block, range.count),
                           mir::Borrow(unit, block, value)}},
              .type = array_type});
  return StoreIntoUnionStorage(unit, block, array, replaced);
}

}  // namespace

auto WritesBitsOfACharacter(const AccessPath& path) -> bool {
  return FirstStepWithinIs<StepToCharacter>(path) &&
         path.descent.WithinValue().size() > 1;
}

auto BuildStoreExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId rhs_id) -> mir::Expr {
  // A store carries the right-hand side to the destination's declared
  // representation (LRM 10.7, 10.8).
  rhs_id = ConvertToType(
      unit, block, rhs_id, PathValueType(unit, block.Body(), path));
  // Replacing the whole of what a capability wrapper holds acts on the wrapper
  // -- the value lands in its storage and it reports the change to whatever is
  // watching -- so it is a call taking the wrapper as its destination. A store
  // that descends writes a part, which reaches storage the way a read does and
  // assigns through what it reaches.
  const std::optional<mir::ExprId> wrapper =
      StoredWrapper(unit, block.Body(), path.owner);
  if (path.descent.empty() && wrapper.has_value()) {
    // The operands are the destination and the value, and nothing else: the
    // engine the wrapper reports through is the ambient one, which has the
    // standing of a stack pointer rather than of program data.
    return mir::Expr{
        .data =
            mir::CallExpr{
                .callee =
                    mir::Direct{
                        .target = support::BuiltinFn::kSet,
                        .receiver = wrapper},
                .arguments = {rhs_id}},
        .type = unit.builtins.void_type};
  }
  // A write within the value storage holds lands as the first step into that
  // value decides.
  if (FirstStepWithinIs<StepToUnionMember>(path)) {
    if (const auto* range =
            std::get_if<StepToArrayRange>(&path.descent.back().to)) {
      return StoreArrayRangeIntoUnionStorage(unit, block, path, *range, rhs_id);
    }
    return StoreIntoUnionStorage(unit, block, path, rhs_id);
  }
  if (FirstStepWithinIs<StepToCharacter>(path)) {
    return PutCharacterExpr(unit, block, path, rhs_id);
  }
  if (std::optional<mir::Expr> slice =
          AssignWindowExpr(unit, block, path, rhs_id)) {
    return *std::move(slice);
  }
  if (FirstStepWithinIs<StepToBits>(path)) {
    return StoreBitsExpr(unit, block, path, rhs_id);
  }
  return mir::MakeAssignExpr(
      unit.builtins,
      ReachedForWrite(unit, block, path, WriteEnd::kLanded, std::identity{}),
      rhs_id);
}

}  // namespace lyra::lowering::hir_to_mir
