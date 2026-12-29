#include "lyra/runtime/randomize.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/class_object.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/randomize_call.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/container_core.hpp"
#include "lyra/value/dynamic_array_type.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/library_value_types.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/queue_type.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_type_kind.hpp"

namespace lyra::runtime {

namespace {

auto CallOf(const value::ObjectRef& handle) -> RandomizeCall& {
  auto* call = handle.Get<RandomizeCall>();
  if (call == nullptr || call->definition != &RandomizeCall::kDefinition) {
    throw InternalError(
        "randomize: a handle names no call of `randomize()` -- please report "
        "this as a bug");
  }
  return *call;
}

// The modes of whatever owns the storage `variable` names: the object for a
// property, and the run for a static property or anything else that lives as
// long as the run.
auto ModesOf(const ErasedReference& variable) -> RandomizationModes& {
  return std::visit(
      Overloaded{
          [](GcObject* object) -> RandomizationModes& {
            return object->Modes();
          },
          [](std::monostate) -> RandomizationModes& {
            return StaticRandomizationModes();
          },
          [](const HeldByVariable&) -> RandomizationModes& {
            return StaticRandomizationModes();
          },
          [](const HeldByNet&) -> RandomizationModes& {
            return StaticRandomizationModes();
          }},
      variable.holder);
}

// The random variable `declared` names the whole of, as its owner keeps its
// mode and its cycle.
auto VariablePathOf(const ErasedReference& declared) -> RandomVariablePath {
  const auto at = std::bit_cast<std::uintptr_t>(declared.storage);
  const auto* const* object = std::get_if<GcObject*>(&declared.holder);
  return RandomVariablePath{
      .declared = object == nullptr
                      ? at
                      : at - std::bit_cast<std::uintptr_t>(
                                 static_cast<const void*>(*object)),
      .steps = {}};
}

auto Begin(
    ClassObject* object, bool listed, RuntimeEffects& runtime,
    base::SourceLocation at) -> value::ObjectRef {
  auto made = std::make_unique<RandomizeCall>(
      runtime, object->Generator(), SelfHandle(object), listed, at);
  value::ObjectRef handle = AdoptObject(made.release());
  // `pre_randomize()` runs on the object before its random handles are asked
  // for the objects they reach, since the hook may make them (LRM 18.6.2).
  ObjectPreRandomize(object);
  return handle;
}

}  // namespace

auto RandomizeObject(
    ClassObject* object, RuntimeEffects& runtime, base::SourceLocation at)
    -> value::ObjectRef {
  return Begin(object, false, runtime, at);
}

auto RandomizeObjectListed(
    ClassObject* object, RuntimeEffects& runtime, base::SourceLocation at)
    -> value::ObjectRef {
  return Begin(object, true, runtime, at);
}

auto RandomizeScope(RuntimeEffects& runtime, base::SourceLocation at)
    -> value::ObjectRef {
  auto made = std::make_unique<RandomizeCall>(
      runtime, runtime.Running().generator.Get(), value::ObjectRef{}, true, at);
  return AdoptObject(made.release());
}

// The object the call is made on, and every object the call has joined, is
// asked for the objects its own random handles reach, by their own modes (LRM
// 18.5.8, 18.6.2), each after its hook, since the hook may make them; a hook
// runs once however many statements the call makes. A call listing what it
// chooses makes every handle it does not list a state variable (LRM 18.11), so
// the object's own handles reach nothing, and the call names the ones it
// lists. The list grows as it is walked, so it is walked by position.
void RandomizeReachObjects(const value::ObjectRef& problem) {
  RandomizeCall& p = CallOf(problem);
  if (GcObject* object = ObjectRootOf(p.Object());
      object != nullptr && !p.Lists()) {
    ObjectRandObjects(*object, problem, p.WrittenAt());
  }
  std::size_t position = 0;
  while (position < p.Nested().size()) {
    const value::ObjectRef reached = p.Nested()[position];
    GcObject& nested = *ObjectRootOf(reached);
    if (position == p.PreRandomized()) {
      ObjectPreRandomize(&nested);
      p.MarkPreRandomized();
    }
    const RandomizeCall::StatingScope stating(p, reached);
    ObjectRandObjects(nested, problem, p.WrittenAt());
    ++position;
  }
}

void RandomizeConstrain(const value::ObjectRef& problem) {
  RandomizeCall& p = CallOf(problem);
  // What the call lists is every variable it names, so what it chooses of
  // each is settled here.
  p.HoldWhatIsNotChosen();
  // Every object declares its random variables before any states a
  // constraint, so a constraint naming one, of its own object or of another
  // the call reaches (LRM 18.5.8), names the variable that was declared. The
  // scope of `std::randomize()` declares nothing but what the call lists.
  if (GcObject* object = ObjectRootOf(p.Object()); object != nullptr) {
    ObjectRandVariables(*object, problem, p.WrittenAt());
  }
  for (const value::ObjectRef& nested : p.Nested()) {
    const RandomizeCall::StatingScope stating(p, nested);
    ObjectRandVariables(*ObjectRootOf(nested), problem, p.WrittenAt());
  }
  for (GcObject* constraining : p.ConstrainingOrder()) {
    ObjectConstrain(*constraining, problem);
  }
}

auto RandomizeFinish(const value::ObjectRef& problem) -> value::Int {
  RandomizeCall& p = CallOf(problem);
  if (p.Failed()) {
    p.Abandon();
    return value::Int::FromInt(0);
  }
  p.Commit();
  if (GcObject* object = ObjectRootOf(p.Object()); object != nullptr) {
    ObjectPostRandomize(object);
  }
  for (const value::ObjectRef& nested : p.Nested()) {
    ObjectPostRandomize(ObjectRootOf(nested));
  }
  return value::Int::FromInt(1);
}

auto ResizeOf(const ErasedReference& whole, const value::ValueType& type)
    -> ArrayResizer {
  const auto resizer = [&](auto resized_into,
                           std::size_t (*count_of)(const void*),
                           std::int64_t max_size) -> ArrayResizer {
    return ArrayResizer{
        .max_size = max_size,
        .count = [whole, count_of] { return count_of(whole.storage); },
        .resize =
            [whole, &type, resized_into](std::size_t count) {
              const value::AnyValue resized = value::AnyValue::Built(
                  type,
                  [&](void* out) { resized_into(whole.storage, count, out); });
              WriteLaidOutThrough(whole, type, resized.Bytes());
            },
        .snapshot = [whole, &type] -> std::function<void()> {
          auto now = std::make_shared<value::AnyValue>(
              value::AnyValue::CopyOf(type, whole.storage));
          return [whole, &type, now] {
            WriteLaidOutThrough(whole, type, now->Bytes());
          };
        }};
  };
  switch (type.Kind()) {
    case value::ValueTypeKind::kDynamicArray:
      return resizer(
          [dynamic = type.AsDynamicArray()](
              const void* array, std::size_t count, void* out) {
            dynamic->Resized(array, count, out);
          },
          &value::DynamicArrayType::Count, value::DynamicArrayCore::MaxSize());
    case value::ValueTypeKind::kQueue:
      return resizer(
          [queue = type.AsQueue()](
              const void* array, std::size_t count, void* out) {
            queue->Resized(array, count, out);
          },
          &value::QueueType::Count, value::QueueType::MaxSize(whole.storage));
    case value::ValueTypeKind::kAssociativeArray:
    case value::ValueTypeKind::kIntegral:
    case value::ValueTypeKind::kFixedArray:
    case value::ValueTypeKind::kOther:
      break;
  }
  throw InternalError(
      "randomize: an array whose size the program chooses is told a type "
      "that is no dynamic array or queue -- please report this as a bug");
}

namespace {

// The cycle a `randc` variable runs through (LRM 18.4.2): every value of its
// width, or the positions of its enumeration's members where it is one.
auto CycleOf(
    RandomizationModes& modes, const DeclaredPart& part, std::uint64_t width)
    -> ConstraintCycle& {
  if (part.members == nullptr) {
    return modes.CycleOf(part.path, width, std::nullopt);
  }
  const std::uint64_t count = part.members->Count();
  return modes.CycleOf(
      part.path, std::bit_width(count == 0 ? 0 : count - 1), count);
}

// The walk the problem `problem` names begun on the whole of the variable
// `whole` names, declared random as `declared` says, for `purpose`: the whole
// is the walk's first part, of the members its enumeration declares where it
// is one.
void BeginWalk(
    const value::ObjectRef& problem, const ErasedReference& whole,
    WalkPurpose purpose, support::RandomQualifier declared) {
  RandomizeCall& p = CallOf(problem);
  RandomizationModes& modes = ModesOf(whole);
  RandomVariablePath path = VariablePathOf(whole);
  const bool listed = p.ListsPart(&modes, path);
  p.Walk() = RandomWalk{
      .purpose = purpose,
      .whole = whole,
      .modes = &modes,
      .parts = {WalkedPart{
          .part =
              DeclaredPart{
                  .path = std::move(path),
                  .qualifier = declared,
                  .members = p.MembersOf(whole),
                  .within = std::nullopt,
                  .listed = listed},
          .elements_within = std::nullopt}}};
}

// The part of the walk the type's code is at.
auto PartAt(RandomWalk& walk) -> WalkedPart& {
  if (walk.parts.empty()) {
    throw InternalError(
        "randomize: a part of a random variable is walked outside any walk -- "
        "please report this as a bug");
  }
  return walk.parts.back();
}

// The part the walk is at, as the call names it.
auto PartOf(RandomWalk& walk) -> RandomPart {
  return RandomPart{.owner = walk.modes, .path = PartAt(walk).part.path};
}

// The walk goes into the part `step` reaches from the one it is at, declared
// random as `qualifier` says, of the enumeration `members` declares where it
// is of one, lying within the array `within` where it lies within one. It
// lies within a part the call lists where the part around it does, or where
// it is one the call lists itself.
void EnterPart(
    RandomizeCall& p, RandomVariablePath::Step step,
    support::RandomQualifier qualifier, const value::Enumeration* members,
    std::optional<std::int64_t> within) {
  RandomWalk& walk = p.Walk();
  const DeclaredPart& around = PartAt(walk).part;
  RandomVariablePath path = around.path.Into(std::move(step));
  const bool listed = around.listed || p.ListsPart(walk.modes, path);
  walk.parts.push_back(
      WalkedPart{
          .part =
              DeclaredPart{
                  .path = std::move(path),
                  .qualifier = qualifier,
                  .members = members,
                  .within = within,
                  .listed = listed},
          .elements_within = std::nullopt});
}

// Whether the call chooses the part `part` of the walk `walk`: as it lists,
// or as the part's declaration and its owner's mode say.
auto ChosenPart(
    const RandomizeCall& p, const RandomWalk& walk, const DeclaredPart& part)
    -> bool {
  return p.Chosen(
      part.qualifier, walk.modes->RandEnabled(part.path), part.listed);
}

}  // namespace

void RandomWalkDeclare(
    const value::ObjectRef& problem, const ErasedReference& whole,
    support::RandomQualifier declared) {
  BeginWalk(
      problem, whole, DeclaringWalk{.chosen_bits = std::nullopt}, declared);
}
void RandomWalkListBits(
    const value::ObjectRef& problem, std::int64_t first, std::int64_t width,
    const ErasedReference& whole, support::RandomQualifier declared) {
  BeginWalk(
      problem, whole,
      DeclaringWalk{
          .chosen_bits =
              value::BitPositions{
                  .lsb = static_cast<std::uint64_t>(first),
                  .width = static_cast<std::uint64_t>(width)}},
      declared);
}
void RandomWalkNested(
    const value::ObjectRef& problem, const ErasedReference& whole) {
  BeginWalk(problem, whole, NestingWalk{}, support::RandomQualifier::kRand);
}
void RandomWalkMode(
    const value::ObjectRef& problem, const ErasedReference& whole) {
  BeginWalk(problem, whole, ModeWalk{}, support::RandomQualifier::kNone);
}

void RandomizeListPart(const value::ObjectRef& problem) {
  RandomizeCall& p = CallOf(problem);
  p.ListPart(PartOf(p.Walk()));
}

namespace {

// The array the storage `array` names, which the walk is at (LRM 18.4): its
// elements lie within the arrays around it. The problem keeps whether the
// call chooses them.
auto EnterArrayPart(RandomizeCall& p, const ErasedReference& array)
    -> WalkedPart& {
  RandomWalk& walk = p.Walk();
  WalkedPart& at = PartAt(walk);
  at.elements_within = at.part.within;
  std::visit(
      Overloaded{
          [&](const DeclaringWalk&) {
            p.DeclareElementsOf(array, ChosenPart(p, walk, at.part));
          },
          [](const NestingWalk&) {}, [](const ModeWalk&) {}},
      walk.purpose);
  return at;
}

}  // namespace

void RandomWalkArray(
    const value::ObjectRef& problem, const ErasedReference& array) {
  EnterArrayPart(CallOf(problem), array);
}

// One whose size the program chooses is declared before its elements, as the
// array they lie within, and made as long as the solve chooses by `resize`.
// One of handles whose size the call may choose joins the objects its
// elements name once that size is chosen (LRM 18.4, 18.6.2).
void RandomWalkResizableArray(
    const value::ObjectRef& problem, const ErasedReference& array,
    const ArrayResizer& resize) {
  RandomizeCall& p = CallOf(problem);
  RandomWalk& walk = p.Walk();
  WalkedPart& at = EnterArrayPart(p, array);
  const RandomPart part = PartOf(walk);
  const bool chosen = ChosenPart(p, walk, at.part);
  std::visit(
      Overloaded{
          [&](const DeclaringWalk&) {
            at.elements_within =
                p.DeclareArray(array, part, resize, chosen, at.part.within);
          },
          [&](const NestingWalk&) {
            at.elements_within =
                p.JoinsElementsOf(array, part, resize, chosen, at.part.within);
          },
          [](const ModeWalk&) {}},
      walk.purpose);
}

// An element is declared as its array is, and is of the enumeration its array
// is of.
void RandomWalkEnter(const value::ObjectRef& problem, std::int64_t position) {
  RandomizeCall& p = CallOf(problem);
  const WalkedPart& at = PartAt(p.Walk());
  EnterPart(
      p,
      RandomVariablePath::Element{
          .position = static_cast<std::size_t>(position)},
      at.part.qualifier, at.part.members, at.elements_within);
}

// An entry is named by the words that order its index (LRM 7.8).
void RandomWalkEnterEntry(
    const value::ObjectRef& problem, const void* index,
    const value::ValueType* index_type, std::int64_t kind) {
  RandomizeCall& p = CallOf(problem);
  std::optional<std::vector<std::uint64_t>> key = value::AssociativeIndexKey(
      static_cast<value::IndexKind>(kind), *index_type, index);
  if (!key.has_value()) {
    const base::SourceLocationScope bound(p.WrittenAt());
    throw SimulationError::LimitOfTheTool(
        "randomizing an associative array of this index type is not yet "
        "supported");
  }
  const WalkedPart& at = PartAt(p.Walk());
  EnterPart(
      p, RandomVariablePath::Entry{.index = *std::move(key)}, at.part.qualifier,
      at.part.members, at.elements_within);
}

// A member of a structure is declared random by its own qualifier (LRM 18.4),
// and is of the enumeration its own type is of, which the walk is told next.
void RandomWalkEnterMember(
    const value::ObjectRef& problem, std::int64_t member, bool cyclic) {
  RandomizeCall& p = CallOf(problem);
  const WalkedPart& at = PartAt(p.Walk());
  EnterPart(
      p,
      RandomVariablePath::Member{.member = static_cast<std::uint32_t>(member)},
      cyclic ? support::RandomQualifier::kRandc
             : support::RandomQualifier::kRand,
      nullptr, at.part.within);
}

void RandomWalkMembers(
    const value::ObjectRef& problem, const value::Enumeration& members) {
  PartAt(CallOf(problem).Walk()).part.members = &members;
}

// A walk reaching the objects handles name has nothing to do in a part that
// can hold no handle, which the type's code then skips.
auto RandomWalkVisitsValues(const value::ObjectRef& problem) -> bool {
  return std::visit(
      Overloaded{
          [](const DeclaringWalk&) { return true; },
          [](const NestingWalk&) { return false; },
          [](const ModeWalk&) -> bool {
            throw InternalError(
                "randomize: a walk for a part's mode enters a structure's "
                "members -- please report this as a bug");
          }},
      CallOf(problem).Walk().purpose);
}

void RandomWalkLeave(const value::ObjectRef& problem) {
  RandomWalk& walk = CallOf(problem).Walk();
  PartAt(walk);
  walk.parts.pop_back();
}

// A value the walk reaches that is no array: declared random, listed, or the
// object a handle names joined to the call, as the walk is for.
void RandomWalkLeaf(
    const value::ObjectRef& problem, const ErasedReference& lent,
    const value::ValueType* type) {
  RandomizeCall& p = CallOf(problem);
  RandomWalk& walk = p.Walk();
  const DeclaredPart& part = PartAt(walk).part;
  void* const storage = lent.storage;
  RandomizationModes& modes = *walk.modes;
  const value::IntegralValueType* integral = type->AsIntegral();
  const bool handle = type == &value::LibraryTypeOf<value::ObjectRef>();
  // The order a `randc` value runs through, which its owner keeps.
  const auto cycle_of =
      [&](const value::IntegralValueType& value_type) -> ConstraintCycle* {
    return support::IsCyclic(part.qualifier)
               ? &CycleOf(modes, part, value_type.Shape().width)
               : nullptr;
  };
  std::visit(
      Overloaded{
          [&](const DeclaringWalk& declaring) {
            // A random handle is a variable of no value the call chooses: the
            // object it names joins the call instead (LRM 18.4).
            if (handle) {
              return;
            }
            const bool chosen = ChosenPart(p, walk, part);
            if (integral == nullptr) {
              // A variable the call holds is a constant to it, whatever its
              // type (LRM 18.8). One it chooses that is not integral is real,
              // the one other kind a random value may be (LRM 18.4).
              if (!chosen) {
                return;
              }
              const base::SourceLocationScope bound(p.WrittenAt());
              throw SimulationError::LimitOfTheTool(
                  "randomizing a real value is not yet supported");
            }
            p.Declare(
                lent, PartOf(walk), storage, *type, chosen, cycle_of(*integral),
                part.members, part.within, declaring.chosen_bits);
          },
          [&](const NestingWalk&) {
            if (!handle || !ChosenPart(p, walk, part)) {
              return;
            }
            if (part.within.has_value() && p.JoinsLater(*part.within)) {
              return;
            }
            const auto& reached =
                *static_cast<const value::ObjectRef*>(storage);
            if (ObjectRootOf(reached) != nullptr) {
              p.AddNested(reached);
            }
          },
          [](const ModeWalk&) {
            throw InternalError(
                "randomize: a walk for a part's mode reaches a value -- "
                "please report this as a bug");
          }},
      walk.purpose);
}

void RandomWalkEnd(const value::ObjectRef& problem) {
  CallOf(problem).Walk().parts.clear();
}

void ConstraintMembersOf(
    const value::ObjectRef& problem, const ErasedReference& variable,
    const value::Enumeration& members) {
  CallOf(problem).Members(variable, members);
}

auto ConstraintArraySize(
    const value::ObjectRef& problem, const ErasedReference& array,
    std::int64_t count) -> std::int64_t {
  return CallOf(problem).ArraySize(array, static_cast<std::size_t>(count));
}

auto ConstraintSizeOpen(
    const value::ObjectRef& problem, const ErasedReference& array) -> bool {
  return CallOf(problem).SizeOpen(array);
}

auto ConstraintHolds(
    const value::ObjectRef& problem, const ErasedReference& array,
    std::int64_t position) -> std::int64_t {
  return CallOf(problem).Holds(array, position);
}

auto ConstraintPastStorage(
    const value::ObjectRef& problem, const ErasedReference& array)
    -> std::int64_t {
  return CallOf(problem).PastStorage(array);
}

auto ConstraintUnknown(const value::ObjectRef& p, std::int64_t like)
    -> std::int64_t {
  return CallOf(p).Unknown(like);
}

void ConstraintIterate(
    const value::ObjectRef& problem, const ErasedReference& array) {
  CallOf(problem).Iterate(array);
}

void ConstraintEnterIteration(
    const value::ObjectRef& problem, const ErasedReference& array) {
  CallOf(problem).EnterIteration(array);
}

void ConstraintLeaveIteration(const value::ObjectRef& problem) {
  CallOf(problem).LeaveIteration();
}

void ConstraintEnterAssumption(
    const value::ObjectRef& problem, std::int64_t term, std::int64_t value) {
  CallOf(problem).EnterAssumption(term, value);
}

void ConstraintLeaveAssumption(const value::ObjectRef& problem) {
  CallOf(problem).LeaveAssumption();
}

auto ConstraintPastEndFails(
    const value::ObjectRef& problem, const ErasedReference& array) -> bool {
  return CallOf(problem).PastEndFails(array);
}

auto ConstraintNoObject(const value::ObjectRef& p, base::SourceLocation at)
    -> std::int64_t {
  return CallOf(p).NoObject(at);
}

auto ConstraintNoInterface(const value::ObjectRef& p, base::SourceLocation at)
    -> std::int64_t {
  return CallOf(p).NoInterface(at);
}

auto ConstraintNoElement(const value::ObjectRef& p, base::SourceLocation at)
    -> std::int64_t {
  return CallOf(p).NoElement(at);
}

auto ConstraintWrongTag(const value::ObjectRef& p, base::SourceLocation at)
    -> std::int64_t {
  return CallOf(p).WrongTag(at);
}

auto RandomizeNextStep(const value::ObjectRef& problem) -> bool {
  return CallOf(problem).NextStep();
}

auto ConstraintComputation(const value::ObjectRef& p) -> std::int64_t {
  return CallOf(p).Computation();
}

void ConstraintComputationReads(
    const value::ObjectRef& p, std::int64_t computation, std::int64_t term) {
  CallOf(p).ComputationReads(computation, term);
}

auto ConstraintComputationReady(
    const value::ObjectRef& p, std::int64_t computation) -> bool {
  return CallOf(p).ComputationReady(computation);
}

auto ConstraintComputationUnknown(
    const value::ObjectRef& p, std::int64_t computation, std::int64_t width)
    -> std::int64_t {
  return CallOf(p).ComputationUnknown(computation, width);
}

auto ConstraintKnown(const value::ObjectRef& p, std::int64_t term) -> bool {
  return CallOf(p).Known(term);
}

auto ConstraintUnnamedPart(
    const value::ObjectRef& p, std::int64_t why, std::int64_t width)
    -> std::int64_t {
  return CallOf(p).UnnamedPart(why, width);
}

auto ConstraintVariableErased(
    const value::ObjectRef& problem, const ErasedReference& variable,
    const void* value, const value::ValueType& type) -> std::int64_t {
  return CallOf(problem).Named(variable, value, type);
}

auto ConstraintConstantErased(
    const value::ObjectRef& problem, const void* value,
    const value::ValueType& type) -> std::int64_t {
  return CallOf(problem).Constant(value, type);
}

auto ConstraintBlockEnabled(GcObject* self, const value::String& name) -> bool {
  return self->Modes().ConstraintEnabled(std::string{name.View()});
}

auto StaticConstraintBlockEnabled(const value::String& key) -> bool {
  return StaticRandomizationModes().ConstraintEnabled(std::string{key.View()});
}

auto ConstraintNegate(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).Negate(a);
}
auto ConstraintBitwiseNot(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).BitwiseNot(a);
}
auto ConstraintReduceAnd(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).ReduceAnd(a);
}
auto ConstraintReduceOr(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).ReduceOr(a);
}
auto ConstraintReduceXor(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).ReduceXor(a);
}
auto ConstraintCountOnes(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).CountOnes(a);
}
auto ConstraintCeilingLog2(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).CeilingLog2(a);
}
auto ConstraintLogicalNot(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t {
  return CallOf(p).LogicalNot(a);
}
auto ConstraintAdd(const value::ObjectRef& p, std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return CallOf(p).Add(a, b);
}
auto ConstraintSubtract(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t {
  return CallOf(p).Subtract(a, b);
}
auto ConstraintMultiply(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t {
  return CallOf(p).Multiply(a, b);
}
auto ConstraintDivide(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return CallOf(p).Divide(a, b, is_signed);
}
auto ConstraintRemainder(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return CallOf(p).Remainder(a, b, is_signed);
}
auto ConstraintBitwiseAnd(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t {
  return CallOf(p).BitwiseAnd(a, b);
}
auto ConstraintBitwiseOr(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t {
  return CallOf(p).BitwiseOr(a, b);
}
auto ConstraintBitwiseXor(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t {
  return CallOf(p).BitwiseXor(a, b);
}
auto ConstraintShiftLeft(
    const value::ObjectRef& p, std::int64_t a, std::int64_t amount)
    -> std::int64_t {
  return CallOf(p).ShiftLeft(a, amount);
}
auto ConstraintShiftRight(
    const value::ObjectRef& p, std::int64_t a, std::int64_t amount,
    bool arithmetic) -> std::int64_t {
  return CallOf(p).ShiftRight(a, amount, arithmetic);
}
auto ConstraintEqual(const value::ObjectRef& p, std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return CallOf(p).Equal(a, b);
}
auto ConstraintLess(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return CallOf(p).Less(a, b, is_signed);
}
auto ConstraintLogicalAnd(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t {
  return CallOf(p).LogicalAnd(a, b);
}
auto ConstraintLogicalOr(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t {
  return CallOf(p).LogicalOr(a, b);
}
auto ConstraintConcatenate(
    const value::ObjectRef& p, std::int64_t high, std::int64_t low)
    -> std::int64_t {
  return CallOf(p).Concatenate(high, low);
}
auto ConstraintSelect(
    const value::ObjectRef& p, std::int64_t condition, std::int64_t then_term,
    std::int64_t else_term) -> std::int64_t {
  return CallOf(p).Select(condition, then_term, else_term);
}
auto ConstraintResize(
    const value::ObjectRef& p, std::int64_t a, std::int64_t width,
    bool sign_extend) -> std::int64_t {
  return CallOf(p).Resize(a, width, sign_extend);
}
auto ConstraintSlice(
    const value::ObjectRef& p, std::int64_t a, std::int64_t position,
    std::int64_t width) -> std::int64_t {
  return CallOf(p).Slice(a, position, width);
}
auto ConstraintReverseBlocks(
    const value::ObjectRef& p, std::int64_t a, std::int64_t block)
    -> std::int64_t {
  return CallOf(p).ReverseBlocks(a, block);
}
auto ConstraintMembership(const value::ObjectRef& p, std::int64_t of)
    -> std::int64_t {
  return CallOf(p).Membership(of);
}
void ConstraintMembershipValue(
    const value::ObjectRef& p, std::int64_t membership, std::int64_t value,
    std::int64_t present) {
  CallOf(p).MembershipValue(membership, value, present);
}
auto ConstraintMembershipHolds(
    const value::ObjectRef& p, std::int64_t membership) -> std::int64_t {
  return CallOf(p).MembershipHolds(membership);
}
auto ConstraintChooses(const value::ObjectRef& p, std::int64_t term) -> bool {
  return CallOf(p).Chooses(term);
}
auto ConstraintHeldValue(const value::ObjectRef& p, std::int64_t term)
    -> std::int64_t {
  return CallOf(p).HeldValue(term);
}

auto ConstraintPrimaryBitsErased(
    const value::ObjectRef& p, std::int64_t first, std::int64_t count,
    const ErasedReference& declared, const ErasedReference& storage)
    -> std::int64_t {
  return CallOf(p).PrimaryBits(first, count, declared, storage);
}
auto ConstraintPrimarySizeErased(
    const value::ObjectRef& p, const ErasedReference& declared,
    const ErasedReference& array) -> std::int64_t {
  return CallOf(p).PrimarySize(declared, array);
}
auto ConstraintPrimaryElementsErased(
    const value::ObjectRef& p, const ErasedReference& declared,
    const ErasedReference& array) -> std::int64_t {
  return CallOf(p).PrimaryElements(declared, array);
}
auto ConstraintPrimaryEveryPartErased(
    const value::ObjectRef& p, const ErasedReference& declared)
    -> std::int64_t {
  return CallOf(p).PrimaryEveryPart(declared);
}
auto ConstraintPrimaryNoPart(const value::ObjectRef& p) -> std::int64_t {
  return CallOf(p).PrimaryNoPart();
}
auto ConstraintPrimaryPlacedBy(const value::ObjectRef& p, std::int64_t position)
    -> std::int64_t {
  return CallOf(p).PrimaryPlacedBy(position);
}
void ConstraintPrimaryMayBe(
    const value::ObjectRef& p, std::int64_t placed, std::int64_t part) {
  CallOf(p).PrimaryMayBe(placed, part);
}

auto ConstraintAdmits(const value::ObjectRef& p, std::int64_t guard) -> bool {
  return CallOf(p).Admits(guard);
}
auto ConstraintHeldAs(const value::ObjectRef& p, std::int64_t term, bool truth)
    -> bool {
  return CallOf(p).HeldAs(term, truth);
}
auto ConstraintUnselected(
    const value::ObjectRef& p, std::int64_t condition, bool truth) -> bool {
  return CallOf(p).Unselected(condition, truth);
}
void ConstraintRequire(const value::ObjectRef& p, std::int64_t condition) {
  CallOf(p).Require(condition);
}
void ConstraintPrefer(
    const value::ObjectRef& p, std::int64_t condition,
    std::span<const std::int64_t> named) {
  CallOf(p).Prefer(condition, named);
}
void ConstraintDisableSoft(
    const value::ObjectRef& p, std::int64_t target, std::int64_t guard) {
  CallOf(p).DisableSoft(target, guard);
}
void ConstraintSolveBefore(
    const value::ObjectRef& p, std::int64_t before, std::int64_t after) {
  CallOf(p).SolveBefore(before, after);
}
auto ConstraintDistribution(
    const value::ObjectRef& p, std::int64_t subject, bool is_signed)
    -> std::int64_t {
  return CallOf(p).Distribution(subject, is_signed);
}
void ConstraintDistributionItem(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t low,
    std::int64_t high, std::int64_t weight, bool per_value) {
  CallOf(p).DistributionItem(distribution, low, high, weight, per_value);
}
void ConstraintDistributionDefault(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t weight) {
  CallOf(p).DistributionDefault(distribution, weight);
}
void ConstraintDistributionRequire(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t guard) {
  CallOf(p).DistributionRequire(distribution, guard);
}
void ConstraintDistributionPrefer(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t guard,
    std::span<const std::int64_t> named) {
  CallOf(p).DistributionPrefer(distribution, guard, named);
}
auto ConstraintUniqueSet(const value::ObjectRef& p) -> std::int64_t {
  return CallOf(p).UniqueSet();
}
void ConstraintUniqueMember(
    const value::ObjectRef& p, std::int64_t set, std::int64_t term,
    std::int64_t present) {
  CallOf(p).UniqueMember(set, term, present);
}
void ConstraintUniqueRequire(
    const value::ObjectRef& p, std::int64_t set, std::int64_t guard) {
  CallOf(p).UniqueRequire(set, guard);
}

auto RandModeBegin(RuntimeEffects& runtime, base::SourceLocation at)
    -> value::ObjectRef {
  auto made = std::make_unique<RandomizeCall>(
      runtime, runtime.Running().generator.Get(), at);
  return AdoptObject(made.release());
}

void RandModeSet(const value::ObjectRef& problem, bool on) {
  RandomWalk& walk = CallOf(problem).Walk();
  walk.modes->SetRand(PartAt(walk).part.path, on);
}

auto RandModeGet(const value::ObjectRef& problem) -> value::Int {
  RandomWalk& walk = CallOf(problem).Walk();
  return value::Int::FromInt(
      walk.modes->RandEnabled(PartAt(walk).part.path) ? 1 : 0);
}

void ObjectRandModeSet(GcObject* object, bool on) {
  object->Modes().SetAllRand(on);
}

void ConstraintModeSet(GcObject* object, const value::String& name, bool on) {
  object->Modes().SetConstraint(std::string{name.View()}, on);
}

auto ConstraintModeGet(GcObject* object, const value::String& name)
    -> value::Int {
  return value::Int::FromInt(
      object->Modes().ConstraintEnabled(std::string{name.View()}) ? 1 : 0);
}

void ObjectConstraintModeSet(GcObject* object, bool on) {
  object->Modes().SetAllConstraints(on);
}

void StaticConstraintModeSet(const value::String& key, bool on) {
  StaticRandomizationModes().SetConstraint(std::string{key.View()}, on);
}

auto StaticConstraintModeGet(const value::String& key) -> value::Int {
  return value::Int::FromInt(
      StaticRandomizationModes().ConstraintEnabled(std::string{key.View()})
          ? 1
          : 0);
}

}  // namespace lyra::runtime
