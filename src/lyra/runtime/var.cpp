#include "lyra/runtime/var.hpp"

#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/open_write.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/waits_reached.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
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
  return TellsChanges() && !OverridesWrites();
}

auto VariableCell::BeginPartialWriteTellingUsers() -> bool {
  if (OverridesWrites()) {
    return false;
  }
  BeforeActedOn();
  return !TellsChanges() && !KeepsOriginals();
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

auto WatchedPlace::Path() const -> PartPath {
  const ErasedReference* const reference = ReachedThrough();
  return reference != nullptr ? reference->path : PartPath{};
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
            return net.holding->reports_to->TellsChanges();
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

namespace {

auto CellAt(void* object) -> VariableCell& {
  return *static_cast<VariableCell*>(object);
}
constexpr WriteDestinationOperations kVariableDestination{
    .tell =
        [](void* object, const PartPath& part, const Change& change,
           bool accumulated) {
          CurrentRuntime().WakeParkedOn(
              CellAt(object), part, change, accumulated);
        },
    .watched_inside =
        [](void* object, const PartPath& part) {
          return CellAt(object).WatchedInside(part);
        },
    .before_modify =
        [](void* object, const PartPath& part, CopyOriginal copy) {
          return CellAt(object).BeforeModify(part, copy);
        },
    .before_modify_bits =
        [](void* object, const PartPath& part, value::IntegralView live,
           value::BitPositions bits) {
          return CellAt(object).BeforeModifyBits(part, live, bits);
        }};

// A wait on an object reevaluates the expression that reached it, so it is
// told nothing about what moved. A class object's properties are never what an
// `always_comb` or `always_latch` is triggered by (LRM 9.2.2.2.1), so an object
// keeps only what its class's sampled reads read (LRM 16.5.1), and that whole,
// whichever part a write modifies.
auto ObjectAt(void* object) -> GcObject& {
  return *static_cast<GcObject*>(object);
}
auto BeforeModifyObject(void* object) -> bool {
  ObjectAt(object).BeforeWrite();
  return false;
}
constexpr WriteDestinationOperations kObjectDestination{
    .tell = [](void* object, const PartPath&, const Change&,
               bool) { ObjectAt(object).PublishChange(); },
    .watched_inside = [](void*, const PartPath&) { return false; },
    .before_modify = [](void* object, const PartPath&,
                        CopyOriginal) { return BeforeModifyObject(object); },
    .before_modify_bits =
        [](void* object, const PartPath&, value::IntegralView,
           value::BitPositions) { return BeforeModifyObject(object); }};

}  // namespace

auto PlaceIn(VariableCell& variable, const PartPath& path) -> DestinationPlace {
  return {
      .object = &variable,
      .operations = &kVariableDestination,
      .path = path,
      .watched = variable.Watched(),
      .keeps_originals = variable.KeepsOriginals()};
}

auto ErasedReference::Place() const -> DestinationPlace {
  return std::visit(
      Overloaded{
          [](std::monostate) { return DestinationPlace{}; },
          [&](const HeldByVariable& variable) {
            return PlaceIn(*variable.cell, path);
          },
          [&](GcObject* object) {
            return DestinationPlace{
                .object = object,
                .operations = &kObjectDestination,
                .path = path,
                .watched = object->Watched(),
                .keeps_originals = object->Samples()};
          },
          // What a net shows moves as the net resolves, and the net tells its
          // own waits then; nothing writes it through a reference.
          [](HeldByNet) { return DestinationPlace{}; }},
      holder);
}

void ErasedReference::AfterModify(
    const PartPath& within, const Change& change, bool accumulated) const {
  const DestinationPlace place = Place();
  if (place.operations != nullptr) {
    place.operations->tell(
        place.object, place.path.Join(within), change, accumulated);
  }
}

auto ErasedReference::WatchedInside(const PartPath& within) const -> bool {
  const DestinationPlace place = Place();
  return place.operations != nullptr &&
         place.operations->watched_inside(
             place.object, place.path.Join(within));
}

auto ErasedReference::BeforeModify(CopyOriginal copy) const -> bool {
  const DestinationPlace place = Place();
  return place.operations != nullptr &&
         place.operations->before_modify(place.object, place.path, copy);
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
            CurrentRuntime().DriveContinuously(*variable.cell);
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
  return std::visit(
      Overloaded{
          [&](std::monostate) -> const void* { return storage; },
          [&](const HeldByVariable& variable) -> const void* {
            return variable.cell->Preponed(storage);
          },
          [&](const GcObject* object) -> const void* {
            return object->Preponed(storage, CurrentRuntime().Now());
          },
          [&](HeldByNet net) -> const void* {
            // A net's default sampled value is its type's, which no
            // initializer decides (LRM 16.5.1), so a read reaching the net
            // before the design arms it, an initializer's, arms it here.
            Observable& reports_to = *net.holding->reports_to;
            if (!reports_to.Sampled()) {
              net.holding->arm_sampling(reports_to);
            }
            return reports_to.Preponed(storage);
          }},
      holder);
}

auto ErasedReference::UnoverriddenContents() const noexcept -> void* {
  const auto* const variable = std::get_if<HeldByVariable>(&holder);
  return variable != nullptr && !variable->cell->EverTakenOver() ? storage
                                                                 : nullptr;
}

namespace {

// The replacing of the part of `variable` at `path`, whichever way the variable
// was reached.
void ReplacePartAt(
    VariableCell& variable, const PartPath& path, const value::ValueType& type,
    void* part, const void* value) {
  const bool accumulated = variable.BeforeModify(path, OriginalOf(type, part));
  const auto assign = [&] { type.Assign(part, value); };
  if (!variable.TellsChanges()) {
    assign();
    return;
  }
  ReplaceLaidOut(
      type, part, variable.WatchedInside(path), assign,
      [&](const Change& change) {
        CurrentRuntime().WakeParkedOn(variable, path, change, accumulated);
      });
}

}  // namespace

void ReplaceAnyBits(
    VariableCell& variable, const PartPath& path, const value::ValueType& type,
    void* part, std::int64_t first, value::ConstIntegralView bits) {
  const value::IntegralShape whole = type.AsIntegral()->Shape();
  const value::BitPositions reached{
      .lsb = static_cast<std::uint64_t>(first), .width = bits.width};
  value::VisitMutableLaidOut(part, whole, [&](auto live) {
    // What an interval keeps of bits is read where they lie as words, so a
    // value laid out as a smaller integer is kept whole.
    bool accumulated = false;
    if constexpr (requires { live.AsDynamic(); }) {
      variable.BeforeActedOn();
      accumulated = variable.KeepsOriginals() &&
                    variable.BeforeModifyBits(path, live, reached);
    } else {
      accumulated = variable.BeforeModify(path, OriginalOf(type, part));
    }
    const auto insert = [&] {
      value::InsertWithin(live, bits, first, reached);
    };
    if (!variable.TellsChanges()) {
      insert();
      return;
    }
    WriteBits(live.AsConst(), reached, insert, [&](const Change& change) {
      CurrentRuntime().WakeParkedOn(variable, path, change, accumulated);
    });
  });
}

template <class Layout>
void ReplaceNarrowBits(
    VariableCell& variable, const PartPath& path, const value::ValueType& type,
    void* part, std::int64_t first, PlaneWords bits, std::uint64_t width) {
  using Word = Layout::Word;
  constexpr bool kFourState = Layout::kDomain == value::StateDomain::kFourState;
  const value::BitPositions reached{
      .lsb = static_cast<std::uint64_t>(first), .width = width};
  const value::WordRun words = value::WordsHolding(reached);
  // Bits over two words, and what a sampling or an interval keeps of them, are
  // rare, and are left to the code for any bits.
  const bool in_one_word = Layout::kWords == 1 || words.end - words.first == 1;
  if (!in_one_word || variable.KeepsOriginals()) [[unlikely]] {
    const std::array given{bits.value, bits.unknown};
    ReplaceAnyBits(
        variable, path, type, part, first,
        value::ViewOfWords(
            given.data(), value::IntegralShape{
                              .width = width,
                              .signedness = value::Signedness::kUnsigned,
                              .domain = value::StateDomain::kFourState}));
    return;
  }
  variable.BeforeActedOn();

  const std::size_t plane =
      Layout::kWords == 1
          ? 1
          : value::WordCountForBits(type.AsIntegral()->Shape().width);
  const std::span<Word> planes(
      static_cast<Word*>(part), kFourState ? 2 * plane : plane);
  Word& value = planes[words.first];
  const std::uint64_t at = reached.lsb % 64U;
  const std::uint64_t mask = value::LowBits(width) << at;
  const auto replaced = [&](std::uint64_t was, std::uint64_t by) {
    return (was & ~mask) | (by << at);
  };
  PlaneWords was{.value = value};
  PlaneWords is{.value = replaced(was.value, bits.value)};
  value = static_cast<Word>(is.value);
  if constexpr (kFourState) {
    Word& unknown = planes[plane + words.first];
    was.unknown = unknown;
    is.unknown = replaced(was.unknown, bits.unknown);
    unknown = static_cast<Word>(is.unknown);
  }

  if (!variable.HasObserverRecord()) {
    if (!variable.Quiet()) {
      variable.WakeReachedAlone();
    }
    return;
  }
  CurrentRuntime().WakeParkedOn(
      variable, path, Change::InWord(words.first, was, is, reached));
}

template void ReplaceNarrowBits<
    IntegralLayout<std::uint8_t, 1, value::StateDomain::kTwoState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<
    IntegralLayout<std::uint16_t, 1, value::StateDomain::kTwoState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<
    IntegralLayout<std::uint32_t, 1, value::StateDomain::kTwoState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<
    IntegralLayout<std::uint64_t, 1, value::StateDomain::kTwoState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<IntegralLayout<
    std::uint64_t, std::dynamic_extent, value::StateDomain::kTwoState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<
    IntegralLayout<std::uint8_t, 1, value::StateDomain::kFourState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<
    IntegralLayout<std::uint16_t, 1, value::StateDomain::kFourState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<
    IntegralLayout<std::uint32_t, 1, value::StateDomain::kFourState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<
    IntegralLayout<std::uint64_t, 1, value::StateDomain::kFourState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);
template void ReplaceNarrowBits<IntegralLayout<
    std::uint64_t, std::dynamic_extent, value::StateDomain::kFourState>>(
    VariableCell&, const PartPath&, const value::ValueType&, void*,
    std::int64_t, PlaneWords, std::uint64_t);

void VariableCell::ReplacePart(
    const value::ValueType& type, void* part, const void* value,
    std::span<const std::int64_t> steps) {
  ReplacePartAt(*this, PartPath::FromSteps(steps), type, part, value);
}

void ErasedReference::ReplacePart(
    const value::ValueType& type, void* part, const void* value,
    std::span<const std::int64_t> steps) const {
  ReplacePartAt(
      Variable(), path.Join(PartPath::FromSteps(steps)), type, part, value);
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

namespace {

// An overridden write of the part of a variable `reference` names, which lands
// in the part and is taken back out of it once the write is over: the variable
// is then handed the part as the write left it.
class OverriddenPartWrite final : public OverriddenWrite {
 public:
  OverriddenPartWrite(const ErasedReference& reference, OwnedOriginal before)
      : reference_(reference), before_(std::move(before)) {
  }

  [[nodiscard]] auto LandsIn() -> void* override {
    return reference_.storage;
  }
  void Apply() override {
    before_->Exchange();
    reference_.WritePart([&] { before_->Exchange(); });
  }

 private:
  ErasedReference reference_;
  OwnedOriginal before_;
};

}  // namespace

auto ErasedReference::PartDestination(CopyOriginal copy) const
    -> WriteDestination {
  if (OverridesWrites()) {
    return WriteDestination(
        std::make_unique<OverriddenPartWrite>(
            *this, copy(CurrentRuntime().StorageForEffects())));
  }
  return {storage, Place()};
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
