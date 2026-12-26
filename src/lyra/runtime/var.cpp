#include "lyra/runtime/var.hpp"

#include <bit>
#include <cstdint>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/value/kept_copy.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

VariableTakeovers::VariableTakeovers() = default;
VariableTakeovers::~VariableTakeovers() = default;

VariableCell::VariableCell() = default;
VariableCell::~VariableCell() = default;

void VariableCell::WritePart(OwnedCall write) {
  TakeoversBegun().WritePart(std::move(write));
}

auto VariableCell::Watched() const -> bool {
  return (HasEnrolled() || Sampled()) && !OverridesWrites();
}

auto VariableCell::BeginPartialWriteTellingUsers() -> bool {
  if (OverridesWrites()) {
    return false;
  }
  BeforeActedOn();
  return !Watched();
}

auto VariableCell::ReportsTo() const -> WatchedPlace {
  return WatchedPlace{this};
}

namespace {

// The low two bits of a place's word say what the rest is the address of: of
// what occurrences are reported to, of a member a reference was bound into, or
// of a reference the place was reached through, which is read only while the
// word is being turned into a leaf and so lives at least that long. An address
// of each kind is of an object aligned past them.
constexpr std::uintptr_t kThroughAMember = 1;
constexpr std::uintptr_t kThroughAReference = 2;
constexpr std::uintptr_t kKindBits = kThroughAMember | kThroughAReference;

}  // namespace

WatchedPlace::WatchedPlace(const Observable* reported_to)
    : word_(std::bit_cast<std::uintptr_t>(reported_to)) {
}

auto WatchedPlace::Through(const ErasedReference& reference) -> WatchedPlace {
  WatchedPlace place;
  if (reference.member == nullptr) {
    place.word_ =
        std::bit_cast<std::uintptr_t>(&reference) | kThroughAReference;
  } else {
    place.word_ =
        std::bit_cast<std::uintptr_t>(reference.member) | kThroughAMember;
  }
  return place;
}

auto WatchedPlace::FromWord(void* word) -> WatchedPlace {
  WatchedPlace place;
  place.word_ = std::bit_cast<std::uintptr_t>(word);
  return place;
}

auto WatchedPlace::Word() const -> void* {
  return std::bit_cast<void*>(word_);
}

auto WatchedPlace::Member() const -> const ErasedReference* {
  if ((word_ & kKindBits) != kThroughAMember) {
    return nullptr;
  }
  return std::bit_cast<const ErasedReference*>(word_ & ~kKindBits);
}

auto WatchedPlace::ReachedThrough() const -> const ErasedReference* {
  if ((word_ & kKindBits) == 0) {
    return nullptr;
  }
  return std::bit_cast<const ErasedReference*>(word_ & ~kKindBits);
}

auto WatchedPlace::PathOf(std::span<const std::int64_t> steps) const
    -> PartPath {
  const PartPath within = PartPath::FromSteps(steps);
  if (const ErasedReference* reference = ReachedThrough()) {
    return reference->path.Join(within);
  }
  return within;
}

auto WatchedPlace::ReportedTo() const -> Observable* {
  if (const ErasedReference* reference = ReachedThrough()) {
    return reference->ReportsTo();
  }
  return std::bit_cast<Observable*>(word_);
}

auto WatchedPlace::WrittenTo() const -> WrittenStorage {
  if (const ErasedReference* reference = ReachedThrough()) {
    return reference->WrittenTo();
  }
  return std::bit_cast<Observable*>(word_);
}

auto ErasedReference::OverridesWrites() const -> bool {
  return std::visit(
      Overloaded{
          [](std::monostate) { return false; },
          [](const HeldByVariable& variable) {
            return variable.cell->OverridesWrites();
          },
          [](const GcObject*) { return false; },
          [](const HeldByNet&) { return false; }},
      holder);
}

auto ErasedReference::Watched() const -> bool {
  return std::visit(
      Overloaded{
          [](std::monostate) { return false; },
          [](const HeldByVariable& variable) {
            return variable.cell->Watched();
          },
          [](const GcObject* object) { return object->Watched(); },
          [](const HeldByNet& net) {
            return net.holding->reports_to->HasEnrolled();
          }},
      holder);
}

// Of what a reference is written through, only a variable is used by processes
// that wait together for a clock: an object's property never is, and a net is
// not written through one.
auto ErasedReference::BeginWatchedPartialWrite() const -> bool {
  const auto* const variable = std::get_if<HeldByVariable>(&holder);
  return variable != nullptr && variable->cell->BeginPartialWrite();
}

void ErasedReference::BeforeActedOn() const {
  if (const auto* const variable = std::get_if<HeldByVariable>(&holder)) {
    variable->cell->BeforeActedOn();
  }
}

void ErasedReference::AfterModify(
    const PartPath& within, const Change& change, bool accumulated) const {
  std::visit(
      Overloaded{
          [](std::monostate) {},
          [&](const HeldByVariable& variable) {
            current_runtime().WakeParkedOn(
                *variable.cell, path.Join(within), change, accumulated);
          },
          [](GcObject* object) { object->PublishChange(); },
          // What a net shows moves as the net resolves, and the net tells its
          // own waits then; nothing writes it through a reference.
          [](HeldByNet) {}},
      holder);
}

auto ErasedReference::WatchedInside(const PartPath& within) const -> bool {
  return std::visit(
      Overloaded{
          [](std::monostate) { return false; },
          [&](const HeldByVariable& variable) {
            return NamesItsPart() &&
                   variable.cell->WatchedInside(path.Join(within));
          },
          [](GcObject*) { return false; }, [](HeldByNet) { return false; }},
      holder);
}

auto ErasedReference::ReportsTo() const -> Observable* {
  return std::visit(
      Overloaded{
          [](std::monostate) -> Observable* { return nullptr; },
          [](const HeldByVariable& variable) -> Observable* {
            return variable.cell;
          },
          [](GcObject* object) -> Observable* {
            return &object->EventSource();
          },
          [](HeldByNet held) -> Observable* {
            return held.holding->reports_to;
          }},
      holder);
}

void ErasedReference::ForEachWaitListReachedBy(
    const VariablePart& within,
    base::FunctionRef<void(WaitsReached)> visit) const {
  Observable* const reported_to = ReportsTo();
  if (reported_to == nullptr) {
    return;
  }
  reported_to->ForEachWaitListReachedBy(
      VariablePart{.path = path.Join(within.path), .run = within.run}, visit);
}

auto ErasedReference::WrittenTo() const -> WrittenStorage {
  return std::visit(
      Overloaded{
          [](std::monostate) -> WrittenStorage { return std::monostate{}; },
          [](const HeldByVariable& variable) -> WrittenStorage {
            return variable.cell;
          },
          [](GcObject* object) -> WrittenStorage {
            return &object->EventSource();
          },
          [](HeldByNet held) { return held.holding->written_to; }},
      holder);
}

void ErasedReference::DriveContinuously() const {
  std::visit(
      Overloaded{
          [](std::monostate) {},
          [](const HeldByVariable& variable) {
            current_runtime().DriveContinuously(*variable.cell);
          },
          [](GcObject*) {}, [](HeldByNet) {}},
      holder);
}

void ErasedReference::WritePart(OwnedCall write) const {
  if (const auto* const variable = std::get_if<HeldByVariable>(&holder)) {
    variable->cell->WritePart(std::move(write));
  }
}

void ErasedReference::ArmSampling() const {
  std::visit(
      Overloaded{
          [](std::monostate) {},
          [](const HeldByVariable& variable) {
            variable.arm_sampling(*variable.cell);
          },
          [](GcObject*) {},
          [](HeldByNet net) {
            net.holding->arm_sampling(*net.holding->reports_to);
          }},
      holder);
}

auto ErasedReference::Preponed() const -> const void* {
  const SimTime now = current_runtime().Now();
  return std::visit(
      Overloaded{
          [&](std::monostate) -> const void* { return storage; },
          [&](const HeldByVariable& variable) -> const void* {
            return variable.cell->Preponed(storage, now);
          },
          [&](const GcObject* object) -> const void* {
            return object->Preponed(storage, now);
          },
          [&](HeldByNet net) -> const void* {
            // A net's default sampled value is its type's, which no
            // initializer decides (LRM 16.5.1), so a read reaching the net
            // before the design arms it, an initializer's, arms it here.
            Observable& reports_to = *net.holding->reports_to;
            if (!reports_to.Sampled()) {
              net.holding->arm_sampling(reports_to);
            }
            return reports_to.Preponed(storage, now);
          }},
      holder);
}

void KeepSampledProperty(
    const ErasedReference& property, const value::ValueType& type) {
  GcObject* const* object = std::get_if<GcObject*>(&property.holder);
  if (object == nullptr) {
    throw InternalError(
        "KeepSampledProperty: a reference names storage no object holds -- "
        "please report this as a bug");
  }
  (*object)->KeepSampled(property.storage, type);
}

void ErasedReference::AdmitStep() const {
  if (OverridesWrites()) {
    throw SimulationError::LimitOfTheTool(
        "lending part of a variable a procedural continuous assignment holds "
        "is not yet supported");
  }
}

auto PositionsASliceWrites(
    std::optional<std::int64_t> start, std::int64_t count, std::int64_t size)
    -> std::ranges::iota_view<std::int64_t, std::int64_t> {
  if (!start.has_value()) {
    return {};
  }
  const PositionRun written = Within(
      PositionRun{.first = *start, .count = count},
      PositionRun{.first = 0, .count = size});
  return {written.first, EndOf(written)};
}

void ExchangeLaidOut(const value::ValueType& type, void* live, void* kept) {
  const value::KeptCopy held(type, live);
  type.Assign(live, kept);
  type.Assign(kept, held.Bytes());
}

auto WrittenPart::BeforeModifyBits(
    const PartPath& within, value::IntegralView live,
    value::BitPositions bits) const -> bool {
  if (object != nullptr) {
    object->BeforeWrite();
  }
  return place != nullptr &&
         place->BeforeModifyBits(path.Join(within), live, bits);
}

// A variable keeps the original of the part a write modifies. A class
// object's properties are never what an `always_comb` or `always_latch` is
// triggered by (LRM 9.2.2.2.1), so an object keeps only what its class's
// sampled reads read (LRM 16.5.1), and that whole, whichever part a write
// modifies. A net's shown value moves as the net resolves.
auto WrittenPartThrough(const ErasedReference& lent) -> WrittenPart {
  return std::visit(
      Overloaded{
          [](std::monostate) -> WrittenPart { return {}; },
          [&](const HeldByVariable& variable) -> WrittenPart {
            if (!lent.NamesItsPart()) {
              return {};
            }
            return {.place = variable.cell, .path = lent.path};
          },
          [](GcObject* object) -> WrittenPart {
            if (!object->Samples()) {
              return {};
            }
            return {.object = object};
          },
          [](HeldByNet) -> WrittenPart { return {}; }},
      lent.holder);
}

auto StepFormedAt(value::Formation formed, const PartPath& step) -> StepFormed {
  switch (formed) {
    case value::Formation::kExisting:
      return ElementThere{};
    case value::Formation::kNowhere:
      return ElementNowhere{};
    case value::Formation::kMade:
      return ElementMade{
          .element = step.IsInexact()
                         ? std::nullopt
                         : std::optional<PositionRun>(PositionRun{
                               .first = step.Steps().front(), .count = 1})};
  }
  throw InternalError("StepFormedAt: unknown formation");
}

void UnknownWriteOutcome() {
  throw InternalError(
      "WriteBracket: a write learned an outcome it cannot have -- please "
      "report this as a bug");
}

auto ErasedReference::Part(
    void* storage, const StepFormed& formed, const PartPath& within,
    bool accumulated) const -> ErasedReference {
  return std::visit(
      Overloaded{
          [&](const ElementThere&) -> ErasedReference {
            return {
                .holder = holder,
                .storage = storage,
                .path = path.Join(within)};
          },
          [&](const ElementNowhere&) -> ErasedReference {
            return {.holder = std::monostate{}, .storage = storage};
          },
          [&](const ElementMade& made) -> ErasedReference {
            if (Watched()) {
              AfterModify(PartPath{}, made.ChangeMade(), accumulated);
            }
            return {
                .holder = holder,
                .storage = storage,
                .path = path.Join(within)};
          }},
      formed);
}

auto LeaseObject(const ErasedReference& reference) -> LeasedReference {
  GcObject* const* object = std::get_if<GcObject*>(&reference.holder);
  if (object == nullptr) {
    throw InternalError(
        "LeaseObject: a reference leased for the object it names storage of "
        "names storage no object holds -- please report this as a bug");
  }
  return {StorageLease((*object)->weak_from_this().lock()), reference};
}

}  // namespace lyra::runtime
