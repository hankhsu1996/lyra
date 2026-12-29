#include "lyra/lowering/hir_to_mir/access_path.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <initializer_list>
#include <iterator>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/object_change.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/object_operand.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/mir/whole_select.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/part_step.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// `step` as a step a reference may take, none where LRM 13.5.2 does not list
// what it reaches among what may be passed by reference: a tagged union's
// member, which shares its storage with the union's other members.
auto AsLendable(const StorageStep& step) -> std::optional<LendableStep> {
  const auto lendable = [&](const auto& kind) -> std::optional<LendableStep> {
    return LendableStep{.to = kind, .part_type = step.part_type};
  };
  return std::visit(
      Overloaded{
          [&](const StepToElement& element) { return lendable(element); },
          [&](const StepToAssocElement& element) { return lendable(element); },
          [&](const StepToComponent& component) { return lendable(component); },
          [](const StepToTaggedMember&) -> std::optional<LendableStep> {
            return std::nullopt;
          }},
      step.to);
}

// The steps of `path`, which is lent as a reference. A source text passing by
// reference what LRM 13.5.2 does not list is refused before this layer, so a
// step no reference may take is a producer's mistake.
auto LentSteps(const AccessPath& path) -> std::vector<LendableStep> {
  std::vector<LendableStep> steps;
  for (const StorageStep& step : path.descent.ToStorage()) {
    if (const std::optional<LendableStep> lendable = AsLendable(step)) {
      steps.push_back(*lendable);
    }
  }
  if (path.descent.WithinValue().has_value() ||
      steps.size() != path.descent.ToStorage().size()) {
    throw InternalError(
        "access path: a reference names storage with an identity of its own "
        "(LRM 13.5.2), and this lent path reaches a part that has none");
  }
  return steps;
}

// A read of `element`.
auto ElementRead(const StepToElement& element) -> mir::ElementAccess {
  return mir::ElementAccess{
      .entry = support::BuiltinFn::kElement,
      .coordinate = element.position,
      .mutability = support::Mutability::kReadOnly};
}

// The element of type `type` that `access` reaches in `receiver`.
auto ElementPlace(
    const mir::CompilationUnit& unit, mir::Builder block,
    const mir::ElementAccess& access, mir::ExprId receiver, mir::TypeId type)
    -> mir::Expr {
  return mir::MakeDerefExpr(
      block.Add(mir::MakeElementAccess(unit, block, access, receiver, type)),
      type);
}

// The part `step` reaches in the place `receiver`, as the place a write lands
// in. A component is storage of its own and every one is live at once (LRM
// 7.2); a tagged union's member is there only while the tag names it, which
// the access checks first (LRM 7.3.2, 11.9).
auto PartForWrite(
    const mir::CompilationUnit& unit, mir::Builder block,
    const StorageStep& step, mir::ExprId receiver) -> mir::Expr {
  const auto element = [&](support::BuiltinFn entry, mir::ExprId coordinate) {
    return ElementPlace(
        unit, block,
        mir::ElementAccess{
            .entry = entry,
            .coordinate = coordinate,
            .mutability = support::Mutability::kMutable},
        receiver, step.part_type);
  };
  return std::visit(
      Overloaded{
          [&](const StepToElement& to) {
            return element(support::BuiltinFn::kElementMut, to.position);
          },
          [&](const StepToAssocElement& to) {
            return element(support::BuiltinFn::kAssocElementMut, to.key);
          },
          [&](const StepToComponent& to) {
            return mir::MakeFieldAccessExpr(
                receiver, mir::ComponentFieldTarget{.position = to.position},
                step.part_type);
          },
          [&](const StepToTaggedMember& to) {
            return mir::MakeFieldAccessExpr(
                receiver, mir::TagCheckedMemberTarget{.position = to.position},
                step.part_type);
          }},
      step.to);
}

// The part `step` reaches in what `designation` designates within a write in
// progress, as a designation of type `type` within the same write. A tagged
// union's member is checked against the tag where the write lands.
auto DesignatedPart(
    const mir::CompilationUnit& unit, mir::Builder block,
    const StorageStep& step, mir::ExprId designation, mir::TypeId type)
    -> mir::Expr {
  const auto element = [&](support::BuiltinFn entry, mir::ExprId coordinate) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), entry, designation, {coordinate}, type);
  };
  const auto member = [&](support::BuiltinFn entry, mir::CallPart part) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), entry, designation, part, {}, {}, type);
  };
  return std::visit(
      Overloaded{
          [&](const StepToElement& to) {
            return element(support::BuiltinFn::kDesignateElement, to.position);
          },
          [&](const StepToAssocElement& to) {
            return element(support::BuiltinFn::kAssocDesignateElement, to.key);
          },
          [&](const StepToComponent& to) {
            return member(
                support::BuiltinFn::kDesignateComponent,
                mir::CallPart{to.position});
          },
          [&](const StepToTaggedMember& to) {
            return member(
                support::BuiltinFn::kDesignateMember,
                mir::CallPart{
                    mir::TagCheckedMemberTarget{.position = to.position}});
          }},
      step.to);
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

}  // namespace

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
  return VisitKind(
      step,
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
          [&](const StepToSlice& slice) -> Moved {
            const auto* array =
                unit.types.Get(within).As<mir::UnpackedArrayType>();
            if (array == nullptr) {
              return std::unexpected(UnnumberedPart::kOfDynamicValue);
            }
            RequireSettled(unit, block, slice.start);
            return StepPosition{
                .offset = parts_of(
                    slice.start,
                    mir::PositionCountOf(unit, array->element_type)),
                .names_a_part = known(slice.start)};
          },
          [&](const StepToComponent& component) -> Moved {
            return StepPosition{
                .offset = literal(
                    mir::PositionLayoutOf(unit, within)
                        .component_offsets.at(component.position.value)),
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
          [](const StepToQueueSlice&) -> Moved {
            return std::unexpected(UnnumberedPart::kOfDynamicValue);
          },
          // An array range is a dynamic array of the elements it names, which
          // the program counts (LRM 11.4.14.4).
          [](const StepToArrayRange&) -> Moved {
            return std::unexpected(UnnumberedPart::kOfDynamicValue);
          }});
}

namespace {

// `steps` taken from `owner`.
auto PathFrom(PathOwner owner, std::span<const DescentStep> steps)
    -> AccessPath {
  AccessPath path{.owner = std::move(owner), .descent = {}};
  for (const DescentStep& step : steps) {
    path.descent.Append(step);
  }
  return path;
}

// A path that takes at least one step, as what it reaches before its last step
// and that step.
struct SplitPath {
  AccessPath before;
  DescentStep last;
};
auto SplitLastStep(const AccessPath& path) -> SplitPath {
  const std::vector<DescentStep> steps = path.descent.Steps();
  return SplitPath{
      .before = PathFrom(path.owner, std::span(steps).first(steps.size() - 1)),
      .last = steps.back()};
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

// Several elements in a row, as an operation of the array's type names them: by
// the positions that bound them, and, where the program computes it, how many
// there are (LRM 7.4.5, 7.10.1, 11.4.14.4).
struct ElementRun {
  std::vector<mir::ExprId> positions;
  std::optional<mir::ExprId> count = std::nullopt;
};

// `run` as the operation is handed it, each by reference.
auto RunArguments(
    const mir::CompilationUnit& unit, mir::Builder block, const ElementRun& run)
    -> std::vector<mir::ExprId> {
  std::vector<mir::ExprId> arguments;
  for (const mir::ExprId position : run.positions) {
    arguments.push_back(
        mir::Borrow(
            unit, block,
            ConvertToType(
                unit, block, position, mir::PositionType(unit.types))));
  }
  if (run.count.has_value()) {
    arguments.push_back(mir::Borrow(unit, block, *run.count));
  }
  return arguments;
}

// `run` of the array `receiver` read as a value of `type`, which the array
// type's own body `answers`, at `type_arguments`, makes.
auto ReadRunExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::BuiltinFn answers, std::vector<mir::TypeId> type_arguments,
    const ElementRun& run, mir::ExprId receiver, mir::TypeId type)
    -> mir::Expr {
  return mir::MakeCallExpr(
      mir::Direct{
          .target =
              mir::TypeOperationTarget{
                  .type = block.Get(receiver).type,
                  .answers = answers,
                  .arguments = std::move(type_arguments)},
          .receiver = mir::Borrow(unit, block, receiver)},
      RunArguments(unit, block, run), type);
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
  const auto computes = [] -> mir::ExprData {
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
  const std::vector<DescentStep> steps = path.descent.Steps();
  const auto stepped_into = [&](std::size_t step) {
    return step == 0 ? OwnerValueType(unit, block, path.owner)
                     : steps[step - 1].part_type;
  };
  std::size_t first = steps.size() - 1;
  while (first > 0 && unit.types.Get(stepped_into(first - 1)).IsIntegral()) {
    --first;
  }
  return stepped_into(first);
}

// The steps `within` holds, in order.
auto InOrder(const std::optional<StepsWithinValue>& within)
    -> std::vector<DescentStep> {
  std::vector<DescentStep> steps;
  if (within.has_value()) {
    steps.push_back(
        DescentStep{.to = within->first, .part_type = within->first_type});
    std::ranges::copy(within->below, std::back_inserter(steps));
  }
  return steps;
}

}  // namespace

auto AsDescentStep(const StorageStep& step) -> DescentStep {
  return DescentStep{.to = step.to, .part_type = step.part_type};
}

Descent::Descent(std::initializer_list<DescentStep> steps) {
  for (const DescentStep& step : steps) {
    Append(step);
  }
}

void Descent::Append(const DescentStep& step) {
  // Nothing within a value is laid out apart from it, so below the first step
  // into one every step is within it.
  if (within_value_.has_value()) {
    within_value_->below.push_back(step);
    return;
  }
  std::visit(
      Overloaded{
          [&](const StorageStepKind& kind) {
            to_storage_.push_back(
                StorageStep{.to = kind, .part_type = step.part_type});
          },
          [&](const ValueStepKind& kind) {
            within_value_ = StepsWithinValue{
                .first = kind, .first_type = step.part_type, .below = {}};
          }},
      step.to);
}

auto Descent::Steps() const -> std::vector<DescentStep> {
  std::vector<DescentStep> steps;
  std::ranges::transform(to_storage_, std::back_inserter(steps), AsDescentStep);
  std::ranges::copy(InOrder(within_value_), std::back_inserter(steps));
  return steps;
}

auto Descent::PartType() const -> std::optional<mir::TypeId> {
  if (within_value_.has_value()) {
    return within_value_->below.empty() ? within_value_->first_type
                                        : within_value_->below.back().part_type;
  }
  if (!to_storage_.empty()) {
    return to_storage_.back().part_type;
  }
  return std::nullopt;
}

auto DescendInto(AccessPath base, const DescentStep& step) -> AccessPath {
  base.descent.Append(step);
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
  const std::optional<mir::TypeId> part = path.descent.PartType();
  return part.has_value() ? *part : OwnerValueType(unit, block, path.owner);
}

namespace {

// Where a write in progress that took every step to storage within itself ends:
// landed on the part those steps designate, which is then a place, or still
// the designation, which is then given a value, or written through by an
// operation of the value's own.
enum class WriteEnd : std::uint8_t { kLanded, kDesignated };

// What a write reaches along `steps`, taken from `owner`, `end` saying how a
// write in progress ends. `hold` answers what the steps are taken through for a
// write this opens -- on a capability wrapper, or on an object for its
// property: the write itself, where it ends with the expression opening it, as
// a store's does, or what holds it for longer.
template <typename Hold>
auto ReachedForWrite(
    const mir::CompilationUnit& unit, mir::Builder block, const PathOwner& from,
    std::span<const StorageStep> steps, WriteEnd end, const Hold& hold)
    -> mir::ExprId {
  // The part the steps reach in the place `whole`.
  const auto part_of = [&](mir::ExprId whole) {
    mir::ExprId reached = whole;
    for (const StorageStep& step : steps) {
      reached = block.Add(PartForWrite(unit, block, step, reached));
    }
    return reached;
  };
  const auto from_place = [&](mir::ExprId owner) -> mir::ExprId {
    const mir::TypeId owner_type = block.Get(owner).type;
    const mir::Type& owner_ty = unit.types.Get(owner_type);
    RefuseNetCell(owner_ty);
    // What every part designated within the write is named with: what the
    // write reports to.
    mir::TypeId sink;
    mir::TypeId value;
    mir::ExprId designation;
    if (owner_ty.DereferencesToLanding()) {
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
          mir::MakeCallExpr(
              mir::Direct{
                  .target = support::BuiltinFn::kOpenForWrite,
                  .receiver = owner},
              {}, mir::OpenWriteTo(unit.types, sink))));
      designation = block.Add(
          mir::MakeCallExpr(
              mir::Direct{
                  .target = support::BuiltinFn::kDesignateWhole,
                  .receiver = write},
              {}, mir::DesignationWithin(unit.types, sink, value)));
    } else {
      return part_of(owner);
    }
    // The write designates each storage the steps reach, each one place it can
    // land on, so it knows what forming each one did and keeps no more than
    // the part it lands on.
    for (const StorageStep& step : steps) {
      value = step.part_type;
      designation = block.Add(DesignatedPart(
          unit, block, step, designation,
          mir::DesignationWithin(unit.types, sink, value)));
    }
    switch (end) {
      case WriteEnd::kLanded:
        return block.Add(mir::MakeDerefExpr(designation, value));
      case WriteEnd::kDesignated:
        return designation;
    }
    throw InternalError("access path: unknown end of a write");
  };
  // A property is written through a write opened on its object alone, which
  // the object hears when the write ends; the property is reached through the
  // write.
  return std::visit(
      Overloaded{
          from_place,
          [&](const ObjectProperty& owner) {
            return part_of(block.Add(PropertyStorage(
                unit, block, hold(OpenObjectWrite(unit, block, owner.object)),
                owner.property, owner.type)));
          }},
      from);
}

// The storage the value of `path`'s part is laid out in, as a store reaches
// it. A write within that value is an operation on this storage, which where a
// write in progress designated it is its designation, so the write hears what
// the operation moved.
auto StorageForWrite(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, WriteEnd end) -> mir::ExprId {
  return ReachedForWrite(
      unit, block, path.owner, path.descent.ToStorage(), end, std::identity{});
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
  for (const DescentStep& step : path.descent.Steps()) {
    reached = block.Add(StepForRead(unit, block, step, reached));
  }
  return reached;
}

}  // namespace

auto PathPlace(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  if (!ChangedInPlace(path)) {
    throw InternalError(
        "access path: a part within a value is no place of its own, so nothing "
        "is changed where it lies");
  }
  return StorageForWrite(unit, block, path, WriteEnd::kLanded);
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
auto ElementLeaseFor(const LendableStep& step, const mir::Type& container)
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
          [](const StepToComponent&) -> std::optional<ElementLease> {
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
    const LendableStep& step, mir::ExprId reference) -> mir::ExprId {
  const mir::TypeId type = mir::VariableReferenceTo(
      unit.types, support::LibraryDecl::kVariableReference, step.part_type,
      MutabilityOf(unit, block, reference));
  const auto element = [&](support::BuiltinFn entry, mir::ExprId coordinate) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), entry, reference, {coordinate}, type);
  };
  return block.Add(
      std::visit(
          Overloaded{
              [&](const StepToElement& to) {
                return element(support::BuiltinFn::kReferElement, to.position);
              },
              [&](const StepToAssocElement& to) {
                return element(support::BuiltinFn::kAssocReferElement, to.key);
              },
              [&](const StepToComponent& to) {
                return mir::MakeBuiltinCall(
                    unit, block.Body(), support::BuiltinFn::kReferComponent,
                    reference, mir::CallPart{to.position}, {}, {}, type);
              }},
          step.to));
}

auto PathReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId {
  const std::vector<LendableStep> steps = LentSteps(path);
  mir::ExprId reference = OwnerReference(unit, block, path.owner);
  for (const LendableStep& step : steps) {
    reference = LentStep(unit, block, step, reference);
  }
  return reference;
}

auto StorageOf(const AccessPath& path) -> AccessPath {
  AccessPath storage{.owner = path.owner, .descent = {}};
  for (const StorageStep& step : path.descent.ToStorage()) {
    storage.descent.Append(AsDescentStep(step));
  }
  return storage;
}

auto PathBoundReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, const HoldLease& hold) -> mir::ExprId {
  const std::vector<LendableStep> steps = LentSteps(path);
  const mir::TypeId leased =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kLeasedReference);
  const mir::ExprId owned = OwnerReference(unit, block, path.owner);
  mir::ExprId reference = std::visit(
      Overloaded{
          // Where a member's value is kept may move, and the reference bound is
          // a copy nothing moves, so the member it is copied from is pinned.
          [&](mir::ExprId place) {
            if (!unit.types.Get(block.Get(place).type)
                     .Defines(support::BuiltinFn::kPin)) {
              return owned;
            }
            return block.Add(
                mir::MakeCallExpr(
                    mir::Direct{.target = support::BuiltinFn::kPin}, {owned},
                    block.Get(owned).type));
          },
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
  for (const LendableStep& step : steps) {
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
    const SplitPath split = SplitLastStep(path);
    return StepForRead(
        unit, block, split.last, PlaceForRead(unit, block, split.before));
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
  const mir::TypeId type = step.part_type;
  const auto run = [&](support::BuiltinFn answers,
                       std::vector<mir::TypeId> type_arguments,
                       const ElementRun& elements) {
    return ReadRunExpr(
        unit, block, answers, std::move(type_arguments), elements, receiver,
        type);
  };
  return VisitKind(
      step,
      Overloaded{
          [&](const StepToElement& element) {
            return ElementPlace(
                unit, block, ElementRead(element), receiver, type);
          },
          [&](const StepToAssocElement& element) {
            return ElementPlace(
                unit, block,
                mir::ElementAccess{
                    .entry = support::BuiltinFn::kAssocElement,
                    .coordinate = element.key,
                    .mutability = support::Mutability::kReadOnly},
                receiver, type);
          },
          [&](const StepToComponent& component) {
            return mir::MakeFieldAccessExpr(
                receiver,
                mir::ComponentFieldTarget{.position = component.position},
                type);
          },
          // The member is there only while the tag names it, which the access
          // checks first (LRM 7.3.2, 11.9).
          [&](const StepToTaggedMember& member) {
            return mir::MakeFieldAccessExpr(
                receiver,
                mir::TagCheckedMemberTarget{.position = member.position}, type);
          },
          [&](const StepToBits& bits) {
            return block.SliceOf(receiver, bits.start, type, bits.required_tag);
          },
          // The slice's type fixes how many elements it takes.
          [&](const StepToSlice& slice) {
            return run(
                support::BuiltinFn::kElementSlice, {type},
                ElementRun{.positions = {slice.start}});
          },
          [&](const StepToQueueSlice& slice) {
            return run(
                support::BuiltinFn::kQueueSlice, {},
                ElementRun{.positions = {slice.lowest, slice.highest}});
          },
          [&](const StepToArrayRange& range) {
            return run(
                support::BuiltinFn::kArrayRange, {},
                ElementRun{.positions = {range.start}, .count = range.count});
          },
          [&](const StepToCharacter& character) {
            return mir::MakeBuiltinCall(
                unit, block.Body(), support::BuiltinFn::kGetc, receiver,
                {character.position}, type);
          },
          [&](const StepToUnionMember&) {
            return MemberRead(unit, block, receiver, type);
          }});
}

auto ElementReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const StepToElement& element, mir::TypeId element_type,
    mir::ExprId receiver) -> mir::Expr {
  return mir::MakeElementAccess(
      unit, block, ElementRead(element), receiver, element_type);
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
  SplitPath split = SplitLastStep(path);
  const mir::TypeId declared = split.last.part_type;
  split.last.part_type = PartSelectNaturalType(
      unit, ValueSelectedWithin(unit, block.Body(), path), declared);
  const mir::ExprId receiver = PlaceForRead(unit, block, split.before);
  const mir::ExprId read =
      block.Add(StepRead(unit, block, split.last, receiver));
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
  const auto computed = [&] -> mir::ExprId {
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
                .object_is = property.object_is,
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
                .object_is = property.object_is,
                .property = property.property,
                .type = property.type};
          }},
      path.owner);
  path.descent.ForEachOperand([&](mir::ExprId& operand) {
    operand = NamedAgain(unit, from, to, operand);
  });
  return path;
}

auto LendableSteps(const AccessPath& path) -> std::size_t {
  const std::span<const StorageStep> storage = path.descent.ToStorage();
  return static_cast<std::size_t>(
      std::ranges::find_if_not(
          storage,
          [](const StorageStep& step) {
            return AsLendable(step).has_value();
          }) -
      storage.begin());
}

auto MayBeLent(const AccessPath& path) -> bool {
  return !path.descent.WithinValue().has_value() &&
         LendableSteps(path) == path.descent.ToStorage().size();
}

auto ChangedInPlace(const AccessPath& path) -> bool {
  return !path.descent.WithinValue().has_value();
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
      unit, block, settled.owner, settled.descent.ToStorage(),
      WriteEnd::kDesignated, held_by_a_local);
  // What was reached is held as well: a designation by a local, since a
  // backend may judge at its end whether the write landed, so it outlives the
  // store through it; a place by whatever reaching it computed.
  const mir::ExprId held =
      unit.types.Get(block.Get(reached).type).DereferencesToLanding()
          ? MaterializedTemporary(frame, reached)
          : SettledPlace(unit, frame, reached);
  // Nothing of the design runs within the access, so what the part holds is
  // read where it lies, the entry now there, and nothing is landed on for it.
  const mir::ExprId incoming = PathValueAsDeclared(unit, block, settled);
  return ReadThenWritten{
      .place = PathFrom(held, InOrder(settled.descent.WithinValue())),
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
  // a step reaches, which a select's position may leave (LRM 7.4.5, 11.5.1).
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
  // What is left once narrowed to the positions from `low` up to `high`, none
  // where a select names no part or no position is left.
  const mir::ExprId width = held(
      mir::BuildMachineIntBinary(unit, block, mir::BinaryOp::kSub, high, low));
  const mir::ExprId none = mir::BuildMachineCount(unit, block, 0);
  conditions.push_back(
      mir::BuildMachineIntComparison(
          unit, block, mir::BinaryOp::kGreaterThan, width, none));
  const mir::ExprId kept = held(AllHold(unit, block, conditions));
  return PositionsOfPart{
      .first = first,
      .count = mir::PositionCountOf(unit, within),
      .reached_first =
          held(mir::BuildMachineIntConditional(unit, block, kept, low, none)),
      .reached_count = held(
          mir::BuildMachineIntConditional(unit, block, kept, width, none))};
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
      InOrder(path.descent.WithinValue()));
}

auto NamesTheWhole(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const AccessPath& path) -> bool {
  mir::TypeId within = OwnerValueType(unit, block, path.owner);
  for (const DescentStep& step : path.descent.Steps()) {
    const bool takes_all = VisitKind(
        step, Overloaded{
                  [&](const StepToBits& bits) {
                    return mir::IsFirstPosition(unit, block, bits.start) &&
                           mir::BitsSpanTheWhole(unit, step.part_type, within);
                  },
                  [](const StepToElement&) { return false; },
                  [](const StepToAssocElement&) { return false; },
                  [](const StepToComponent&) { return false; },
                  [](const StepToTaggedMember&) { return false; },
                  [](const StepToSlice&) { return false; },
                  [](const StepToQueueSlice&) { return false; },
                  [](const StepToArrayRange&) { return false; },
                  [](const StepToCharacter&) { return false; },
                  [](const StepToUnionMember&) { return false; }});
    if (!takes_all) return false;
    within = step.part_type;
  }
  return true;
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
  const std::optional<SelectedPart> selected = VisitKind(
      step,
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
          [](const StepToSlice&) -> std::optional<SelectedPart> {
            return std::nullopt;
          },
          [](const StepToQueueSlice&) -> std::optional<SelectedPart> {
            return std::nullopt;
          },
          [](const StepToArrayRange&) -> std::optional<SelectedPart> {
            return std::nullopt;
          }});
  if (!selected.has_value() || !support::FollowingOf(selected->kind).watched) {
    return std::nullopt;
  }
  return selected->number;
}

namespace {

// A write through `character` of the string `path` steps into, `below` being
// the steps under it: the string's `putc`, the write indexing a string is
// defined as (LRM Table 6-9, 6.16.2), putting `value`, or where the write names
// bits of the character (LRM 11.5.1), the character the string holds with those
// bits replaced. That reads the path before the write lands, which is why such
// a path evaluates nothing of its own.
auto PutCharacterExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, const StepToCharacter& character,
    std::span<const DescentStep> below, mir::ExprId value) -> mir::Expr {
  mir::ExprId put = value;
  // A character is a `byte`, so what follows it in a write names its bits,
  // once.
  if (!below.empty()) {
    if (below.size() > 1) {
      throw InternalError(
          "access path: a character is a byte, so a write names its bits "
          "once or not at all, and this descent takes another step");
    }
    const mir::ExprId held = block.AsValue(
        unit.types, PlaceForRead(unit, block, SplitLastStep(path).before));
    put = block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), support::BuiltinFn::kWithSlice, std::nullopt,
            {held, AsStepToBits(below.front()).start, value},
            block.Get(held).type));
  }
  return mir::MakeBuiltinCall(
      unit, block.Body(), support::BuiltinFn::kPutc,
      StorageForWrite(unit, block, path, WriteEnd::kLanded),
      {character.position, put}, unit.builtins.void_type);
}

// `value` written over `run` of the array `path` steps into, the run being
// several elements rather than one storage (LRM 7.4.5, 7.6, 7.10.1,
// 11.4.14.4): the array type's own write of it, `answers` at `type_arguments`,
// handed the array, the run and the value, each by reference, answering the
// positions of the elements it changed. On the array's designation within a
// write in progress it is called on the designation, which stands for the array
// and tells the write that answer.
auto WriteRunExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, support::BuiltinFn answers,
    std::vector<mir::TypeId> type_arguments, const ElementRun& run,
    mir::ExprId value) -> mir::Expr {
  const mir::ExprId written =
      StorageForWrite(unit, block, path, WriteEnd::kDesignated);
  std::vector<mir::ExprId> arguments = RunArguments(unit, block, run);
  arguments.push_back(mir::Borrow(unit, block, value));
  const mir::TypeId reached = block.Get(written).type;
  const mir::Type& reached_type = unit.types.Get(reached);
  const bool designated = reached_type.DereferencesToLanding();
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
  return mir::MakeCallExpr(
      mir::Direct{
          .target =
              mir::TypeOperationTarget{
                  .type = designated ? reached_type.ValueType() : reached,
                  .answers = answers,
                  .arguments = std::move(type_arguments)},
          .receiver = receiver},
      std::move(arguments), mir::ChangedRangeType(unit.types));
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
  mir::ExprId place = StorageForWrite(unit, block, path, WriteEnd::kDesignated);
  for (const DescentStep& step : InOrder(path.descent.WithinValue())) {
    const StepToBits& bits = AsStepToBits(step);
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
// member `member`, of type `member_type`, of the tagged union of type `tagged`
// lying there from the machine integer position `first`: the union's own bits,
// laid out as a packed tagged union is, and the member's within them from the
// first, there only while the tag above them names it (LRM 7.3.2, 11.9).
auto TaggedMemberBits(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId place,
    mir::ExprId first, mir::TypeId tagged, const StepToTaggedMember& member,
    mir::TypeId member_type) -> mir::ExprId {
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
                .member = member.position}};
  return block.Add(
      mir::MakeSliceExpr(
          union_bits, BuildConstantPosition(unit, block, 0),
          StorageBitsFor(unit, storage, member_type), required_tag));
}

// The bits of an untagged union's storage a write below one of its members
// lands on, and whether what lands is bits of a packed value already or a value
// whose positions they are.
struct UnionBits {
  mir::ExprId place;
  bool names_packed_bits = false;
};

// The bits of `storage` the part takes that `below` reach in the member of type
// `member` of the union, the member itself where there is no step. Each step to
// a part laid out in that member moves the first position as it moves a part's
// anywhere (LRM 6.7.1), and a tagged union's member is bits of the union's own,
// which the positions below it are then counted in. An index naming no element
// moves the write past the place its positions are counted in, where it lands
// on no position, as a write of such an element writes nothing (LRM 7.4.5).
// Bits of a part, or a slice of it, are a slice of the bits that part takes
// (LRM 11.5.1). The path's operands below a union's member were settled where
// the path was named, so each is read here as often as the position needs it.
auto UnionBitsReached(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId storage,
    mir::TypeId member, std::span<const DescentStep> below) -> UnionBits {
  const mir::TypeId storage_type = block.Get(storage).type;
  // What the positions are counted in, and the first of the part `within`.
  mir::ExprId place = storage;
  mir::ExprId first = mir::BuildMachineIntLiteral(unit, block, 0);
  mir::TypeId within = member;
  bool selected = false;
  bool names_packed_bits = false;
  // `place` narrowed to the part's own bits, once.
  const auto narrow = [&] {
    if (!selected) {
      place = block.Add(
          mir::MakeSliceExpr(
              place, PositionFrom(unit, block, first),
              StorageBitsFor(unit, storage_type, within)));
      selected = true;
    }
  };
  const auto select = [&](mir::ExprId start, mir::TypeId bits,
                          std::optional<mir::TagInBits> required_tag) {
    narrow();
    place = block.Add(mir::MakeSliceExpr(place, start, bits, required_tag));
  };
  for (const DescentStep& step : below) {
    const auto move = [&] {
      const std::expected<StepPosition, UnnumberedPart> moved =
          PositionOfStep(unit, block, within, step);
      if (!moved || selected) {
        throw InternalError(
            "access path: a member of an untagged union holds only parts its "
            "type numbers (LRM 7.3), and none lies below bits or a slice");
      }
      first = mir::BuildMachineIntBinary(
          unit, block, mir::BinaryOp::kAdd, first, moved->offset);
      if (moved->names_a_part.has_value()) {
        first = mir::BuildMachineIntConditional(
            unit, block, *moved->names_a_part, first,
            mir::BuildMachineCount(
                unit, block,
                mir::PositionCountOf(unit, block.Get(place).type)));
      }
    };
    VisitKind(
        step,
        Overloaded{
            [&](const StepToElement&) { move(); },
            [&](const StepToAssocElement&) { move(); },
            [&](const StepToComponent&) { move(); },
            [&](const StepToUnionMember&) { move(); },
            [&](const StepToQueueSlice&) { move(); },
            [&](const StepToArrayRange&) { move(); },
            [&](const StepToCharacter&) { move(); },
            [&](const StepToTaggedMember& tagged) {
              place = TaggedMemberBits(
                  unit, block, place, first, within, tagged, step.part_type);
              first = mir::BuildMachineIntLiteral(unit, block, 0);
            },
            [&](const StepToBits& bits) {
              select(bits.start, step.part_type, bits.required_tag);
              names_packed_bits = true;
            },
            // A slice stands at its first element's positions, each
            // element taking as many as its type has.
            [&](const StepToSlice& slice) {
              const mir::TypeId position = mir::PositionType(unit.types);
              const std::uint64_t each = mir::PositionCountOf(
                  unit, *unit.types.Get(step.part_type).ContainerElementType());
              select(
                  block.Add(
                      mir::MakeBinary(
                          unit, block.Body(), mir::BinaryOp::kMul,
                          ConvertToType(unit, block, slice.start, position),
                          BuildConstantPosition(
                              unit, block, static_cast<std::int64_t>(each)),
                          position)),
                  StorageBitsFor(unit, storage_type, step.part_type),
                  std::nullopt);
            }});
    within = step.part_type;
  }
  narrow();
  return UnionBits{.place = place, .names_packed_bits = names_packed_bits};
}

// A write of `value` landing on the member of an untagged union `path` first
// steps into within its storage's value, or below it: the member is a view of
// the union's storage, so the write replaces the storage's positions the part
// it lands on takes (LRM 7.3). A slice lying partly outside its array then
// writes the elements it names that are there, as a slice of an array lying
// anywhere does, and one at an unknown index writes none. What a write in
// progress hears is the union's change.
auto StoreIntoUnionStorage(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId value) -> mir::Expr {
  const mir::ExprId storage = UnionStorage(
      unit, block, StorageForWrite(unit, block, path, WriteEnd::kLanded));
  const StepsWithinValue& within = path.descent.WithinValue().value();
  const UnionBits reached =
      UnionBitsReached(unit, block, storage, within.first_type, within.below);
  return mir::MakeAssignExpr(
      unit.builtins, reached.place,
      reached.names_packed_bits
          ? value
          : BuildToPositions(
                unit, block, value, block.Get(reached.place).type));
}

// A write of `value` into the elements `run` names of `array`, which lies
// within a value -- a member of an untagged union, a slice -- and so is no
// storage of its own to be written in place (LRM 7.3, 7.4.5, 11.4.14.4): the
// array as it holds when the write lands, with those elements replaced as the
// array type's own body `answers`, at `type_arguments`, replaces them, written
// over the whole array.
auto StoreRunWithinValue(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& array, support::BuiltinFn answers,
    std::vector<mir::TypeId> type_arguments, const ElementRun& run,
    mir::ExprId value) -> mir::Expr {
  const mir::ExprId held = PathValue(unit, block, array);
  const mir::TypeId array_type = block.Get(held).type;
  std::vector<mir::ExprId> arguments = RunArguments(unit, block, run);
  arguments.push_back(mir::Borrow(unit, block, value));
  const mir::ExprId replaced = block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target =
                  mir::TypeOperationTarget{
                      .type = array_type,
                      .answers = answers,
                      .arguments = std::move(type_arguments)},
              .receiver = mir::Borrow(unit, block, held)},
          std::move(arguments), array_type));
  return BuildStoreExpr(unit, block, array, replaced);
}

// The part `path` ends in, where it is a `Kind` of part of a value.
template <typename Kind>
auto LastStepAs(const AccessPath& path) -> std::optional<Kind> {
  const std::vector<DescentStep> steps = path.descent.Steps();
  if (steps.empty()) return std::nullopt;
  const auto* within = std::get_if<ValueStepKind>(&steps.back().to);
  const auto* kind = within == nullptr ? nullptr : std::get_if<Kind>(within);
  return kind == nullptr ? std::nullopt : std::optional<Kind>(*kind);
}

// The position in the array of the element at `position` of `slice`, which has
// `held` elements: -1, which no array has, where the slice has no element
// there, though the array may (LRM 7.4.5).
auto PositionOfSliceElement(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const StepToSlice& slice, std::uint64_t held, mir::ExprId position)
    -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::ExprId within = EvaluatedOnce(frame, position);
  return PositionFrom(
      unit, block,
      mir::BuildMachineIntConditional(
          unit, block,
          BuildPositionWithin(
              unit, block, within, mir::BuildMachineIntLiteral(unit, block, 0),
              mir::BuildMachineCount(unit, block, held)),
          BuildToInt64Call(
              unit, block, BuildPositionSum(unit, block, slice.start, within)),
          mir::BuildMachineIntLiteral(unit, block, -1)));
}

// Whether `path` reaches its part through a member of an untagged union, which
// is a view of the union's storage rather than storage of its own (LRM 7.3):
// a write below it lands on the storage's positions, found by arithmetic on
// the operands of the steps after the member.
auto ReachesUnionMember(const AccessPath& path) -> bool {
  const std::optional<StepsWithinValue>& within = path.descent.WithinValue();
  return within.has_value() &&
         std::visit(
             Overloaded{
                 [](const StepToUnionMember&) { return true; },
                 [](const StepToBits&) { return false; },
                 [](const StepToSlice&) { return false; },
                 [](const StepToQueueSlice&) { return false; },
                 [](const StepToArrayRange&) { return false; },
                 [](const StepToCharacter&) { return false; }},
             within->first);
}

}  // namespace

auto SelectInto(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath base,
    DescentStep step) -> AccessPath {
  auto* storage = std::get_if<StorageStepKind>(&step.to);
  auto* element =
      storage == nullptr ? nullptr : std::get_if<StepToElement>(storage);
  const std::optional<StepToSlice> slice = LastStepAs<StepToSlice>(base);
  if (slice.has_value() && element != nullptr) {
    SplitPath sliced = SplitLastStep(base);
    element->position = PositionOfSliceElement(
        unit, frame, *slice, SliceCount(unit, sliced.last.part_type),
        element->position);
    base = std::move(sliced.before);
  }
  const bool within_a_slice = LastStepAs<StepToSlice>(base).has_value();
  AccessPath path = DescendInto(std::move(base), step);
  // A write to such a part reads the operands of its steps more than once.
  if (within_a_slice || ReachesUnionMember(path)) {
    return Settled(unit, frame, std::move(path));
  }
  return path;
}

auto AsStepToBits(const DescentStep& step) -> const StepToBits& {
  const auto* kind = std::get_if<ValueStepKind>(&step.to);
  const auto* bits = kind == nullptr ? nullptr : std::get_if<StepToBits>(kind);
  if (bits == nullptr) {
    throw InternalError(
        "access path: a step into a packed value reaches bits of it, and this "
        "one reaches another part");
  }
  return *bits;
}

auto WritesBitsOfACharacter(const AccessPath& path) -> bool {
  const std::optional<StepsWithinValue>& within = path.descent.WithinValue();
  return within.has_value() && !within->below.empty() &&
         std::visit(
             Overloaded{
                 [](const StepToCharacter&) { return true; },
                 [](const StepToBits&) { return false; },
                 [](const StepToSlice&) { return false; },
                 [](const StepToQueueSlice&) { return false; },
                 [](const StepToArrayRange&) { return false; },
                 [](const StepToUnionMember&) { return false; }},
             within->first);
}

auto BuildStoreExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId rhs_id) -> mir::Expr {
  // A store carries the right-hand side to the destination's declared
  // representation (LRM 10.7, 10.8).
  rhs_id = ConvertToType(
      unit, block, rhs_id, PathValueType(unit, block.Body(), path));
  // Replacing the whole of what a capability wrapper holds, or of the part a
  // write in progress designates, acts on that -- the value lands in the
  // storage and whatever is watching hears of the change -- so it is a call
  // taking it as its destination. Any other storage a store reaches is assigned
  // to.
  //
  // The operands are the destination and the value, and nothing else: the
  // engine a change is reported through is the ambient one, which has the
  // standing of a stack pointer rather than of program data.
  const auto set_on = [&](mir::ExprId destination) {
    return mir::MakeCallExpr(
        mir::Direct{
            .target = support::BuiltinFn::kSet, .receiver = destination},
        {rhs_id}, unit.builtins.void_type);
  };
  const std::optional<mir::ExprId> wrapper =
      StoredWrapper(unit, block.Body(), path.owner);
  if (path.descent.empty() && wrapper.has_value()) {
    return set_on(*wrapper);
  }
  const std::optional<StepsWithinValue>& within = path.descent.WithinValue();
  if (!within.has_value()) {
    const mir::ExprId reached =
        StorageForWrite(unit, block, path, WriteEnd::kDesignated);
    return unit.types.Get(block.Get(reached).type).DereferencesToLanding()
               ? set_on(reached)
               : mir::MakeAssignExpr(unit.builtins, reached, rhs_id);
  }
  if (const std::optional<StepToArrayRange> range =
          LastStepAs<StepToArrayRange>(path);
      range.has_value() && !within->below.empty()) {
    return StoreRunWithinValue(
        unit, block, SplitLastStep(path).before,
        support::BuiltinFn::kWithArrayRange, {},
        ElementRun{.positions = {range->start}, .count = range->count}, rhs_id);
  }
  const auto run = [&](support::BuiltinFn answers,
                       std::vector<mir::TypeId> type_arguments,
                       const ElementRun& elements) {
    if (!within->below.empty()) {
      throw InternalError(
          "access path: several elements in a row are written whole, and this "
          "descent takes a step into them for a write");
    }
    return WriteRunExpr(
        unit, block, path, answers, std::move(type_arguments), elements,
        rhs_id);
  };
  return std::visit(
      Overloaded{
          [&](const StepToBits&) {
            return StoreBitsExpr(unit, block, path, rhs_id);
          },
          // The value's type fixes how many elements the slice takes.
          [&](const StepToSlice& slice) {
            if (const std::optional<StepToSlice> inner =
                    LastStepAs<StepToSlice>(path);
                inner.has_value() && !within->below.empty()) {
              return StoreRunWithinValue(
                  unit, block, SplitLastStep(path).before,
                  support::BuiltinFn::kWithElementSlice,
                  {block.Get(rhs_id).type},
                  ElementRun{.positions = {inner->start}}, rhs_id);
            }
            return run(
                support::BuiltinFn::kAssignElementSlice,
                {block.Get(rhs_id).type},
                ElementRun{.positions = {slice.start}});
          },
          [&](const StepToQueueSlice& slice) {
            return run(
                support::BuiltinFn::kAssignQueueSlice, {},
                ElementRun{.positions = {slice.lowest, slice.highest}});
          },
          [&](const StepToArrayRange& range) {
            return run(
                support::BuiltinFn::kAssignArrayRange, {},
                ElementRun{.positions = {range.start}, .count = range.count});
          },
          [&](const StepToCharacter& character) {
            return PutCharacterExpr(
                unit, block, path, character, within->below, rhs_id);
          },
          [&](const StepToUnionMember&) {
            return StoreIntoUnionStorage(unit, block, path, rhs_id);
          }},
      within->first);
}

}  // namespace lyra::lowering::hir_to_mir
