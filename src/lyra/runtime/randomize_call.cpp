#include "lyra/runtime/randomize_call.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/constraint_problem.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/randomize_descriptions.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/enumeration.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

auto IntegralTypeOf(const value::ValueType& type)
    -> const value::IntegralValueType& {
  const value::IntegralValueType* integral = type.AsIntegral();
  if (integral == nullptr) {
    throw InternalError(
        "randomize: a constraint reads a value that is not integral -- please "
        "report this as a bug");
  }
  return *integral;
}

auto WidthOf(const value::ValueType& type) -> std::uint32_t {
  return static_cast<std::uint32_t>(IntegralTypeOf(type).Shape().width);
}

// The operations of the integral type `type`, which a random variable is.
auto IntegralOperationsOf(const value::ValueType& type)
    -> value::ValueOperations {
  return {
      .functions = &value::lyra_rt_integral_operation_functions,
      .type = &type,
      .element = nullptr};
}

// A value of an integral type, its unknown bits apart.
struct Planes {
  TermValue value;
  TermValue unknown;
};

auto ReadPlanes(const void* value, const value::ValueType& type) -> Planes {
  const value::LoadedWords loaded = IntegralTypeOf(type).Load(value);
  const value::ConstIntegralView view = loaded.View();
  Planes planes{
      .value = TermValue(view.value.begin(), view.value.end()),
      .unknown = TermValue(view.unknown.begin(), view.unknown.end())};
  // A two-state type has no unknown bits to lay out.
  planes.unknown.resize(planes.value.size(), 0);
  return planes;
}

// One value of a type known only at run time, lying in `room` and ended when it
// goes.
class Scratch {
 public:
  Scratch(const value::ValueType& type, std::vector<std::byte>& room)
      : type_(&type), room_(&room) {
    room.resize(std::max(room.size(), type.Size() + type.Align()));
  }
  Scratch(const Scratch&) = delete;
  auto operator=(const Scratch&) -> Scratch& = delete;
  Scratch(Scratch&&) = delete;
  auto operator=(Scratch&&) -> Scratch& = delete;
  ~Scratch() {
    if (built_) {
      type_->Destroy(Address());
    }
  }

  [[nodiscard]] auto Address() -> void* {
    void* at = room_->data();
    std::size_t space = room_->size();
    return std::align(type_->Align(), type_->Size(), at, space);
  }
  void MarkBuilt() {
    built_ = true;
  }

 private:
  const value::ValueType* type_;
  std::vector<std::byte>* room_;
  bool built_ = false;
};

// Writes `bits` into the storage `lent` names, of the integral type `type` and
// as wide, as an assignment is written. The value written lies in `room`.
void WriteBits(
    const ErasedReference& lent, const value::ValueType& type,
    const value::ConstIntegralView& bits, std::vector<std::byte>& room) {
  const value::ValueOperations operations = IntegralOperationsOf(type);
  Scratch value(type, room);
  operations.functions->read_from_stream(
      operations, bits, 0, bits.width, value.Address());
  value.MarkBuilt();
  WriteLaidOutThrough(lent, type, value.Address());
}

auto MessageOf(EvaluationErrorKind kind) -> base::DiagMessage {
  switch (kind) {
    case EvaluationErrorKind::kNullObject:
      return base::DiagMessage(
          "a constraint reaches through a null object handle");
    case EvaluationErrorKind::kNullInterface:
      return base::DiagMessage("use of a null virtual interface");
    case EvaluationErrorKind::kNoElement:
      return base::DiagMessage(
          "a constraint reads an element its random array does not hold");
    case EvaluationErrorKind::kWrongTag:
      return base::DiagMessage(
          "a constraint reads a member of a tagged union its tag does not "
          "name");
  }
  throw InternalError(
      "randomize: unknown evaluation error -- please report this as a bug");
}

// Whether the error ends the run, as any use of a null virtual interface does
// (LRM 25.9), where another fails the call alone (LRM 18.5.12).
auto EndsTheRun(EvaluationErrorKind kind) -> bool {
  switch (kind) {
    case EvaluationErrorKind::kNullInterface:
      return true;
    case EvaluationErrorKind::kNullObject:
    case EvaluationErrorKind::kNoElement:
    case EvaluationErrorKind::kWrongTag:
      return false;
  }
  throw InternalError(
      "randomize: unknown evaluation error -- please report this as a bug");
}

// What is told is named to the generated code by the number of its place.
auto NumberOf(Place place) -> std::int64_t {
  return place.at;
}
auto PlaceOf(std::int64_t number) -> Place {
  return Place{static_cast<std::uint32_t>(number)};
}
auto PlacesOf(std::span<const std::int64_t> numbers) -> std::vector<Place> {
  std::vector<Place> places;
  places.reserve(numbers.size());
  std::ranges::transform(numbers, std::back_inserter(places), PlaceOf);
  return places;
}

}  // namespace

constexpr abi::ObjectDefinition RandomizeCall::kDefinition =
    LibraryObjectDefinition<RandomizeCall>();

RandomizeCall::RandomizeCall(
    RuntimeEffects& runtime, DrawRng& generator, value::ObjectRef object,
    bool listed, base::SourceLocation at)
    : GcObject(kDefinition),
      under_way_(std::in_place, at),
      runtime_(&runtime),
      draws_(runtime, generator),
      written_at_(at),
      object_(std::move(object)),
      stating_(ObjectRootOf(object_)),
      statement_(runtime.Descriptions().Begin()) {
  if (listed) {
    listed_.emplace();
  }
}

RandomizeCall::RandomizeCall(
    RuntimeEffects& runtime, DrawRng& generator, base::SourceLocation at)
    : GcObject(kDefinition),
      runtime_(&runtime),
      draws_(runtime, generator),
      written_at_(at),
      statement_(runtime.Descriptions().Begin()) {
}

RandomizeCall::~RandomizeCall() = default;

template <class T>
auto RandomizeCall::TellHolding(
    const T& told, const void* value, const value::ValueType& type) -> Place {
  const value::LoadedWords loaded = IntegralTypeOf(type).Load(value);
  const value::ConstIntegralView view = loaded.View();
  if (view.value.size() == 1) {
    const std::uint64_t unknown =
        view.unknown.empty() ? 0 : view.unknown.front();
    const std::uint64_t held = view.value.front() & ~unknown;
    return statement_.Tell(told, std::span(&held, 1));
  }
  TermValue held(view.value.begin(), view.value.end());
  for (std::size_t i = 0; i < view.unknown.size(); ++i) {
    held[i] &= ~view.unknown[i];
  }
  return statement_.Tell(told, held);
}

auto RandomizeCall::Ask(Question question, std::int64_t of) -> std::int64_t {
  return statement_.Ask(question, PlaceOf(of), draws_.Work());
}

auto RandomizeCall::Chosen(
    support::RandomQualifier declared, bool enabled, bool listed) const
    -> bool {
  if (listed_.has_value() && stating_ == ObjectRootOf(object_)) {
    return listed;
  }
  switch (declared) {
    case support::RandomQualifier::kNone:
      return false;
    case support::RandomQualifier::kRand:
    case support::RandomQualifier::kRandc:
      return enabled;
  }
  throw InternalError("randomize: unknown declaration of a variable");
}

void RandomizeCall::ListPart(const RandomPart& part) {
  if (!listed_.has_value()) {
    throw InternalError(
        "randomize: a part is listed for a call that lists none -- please "
        "report this as a bug");
  }
  listed_->push_back(part);
}

auto RandomizeCall::ListsPart(
    const RandomizationModes* owner, const RandomVariablePath& path) const
    -> bool {
  return listed_.has_value() &&
         std::ranges::any_of(*listed_, [&](const RandomPart& listed) {
           return listed.owner == owner && listed.path == path;
         });
}

void RandomizeCall::HoldWhatIsNotChosen() {
  for (const auto& [v, named] : named_bits_) {
    const Variable& variable = variables_[v];
    if (!variable.chosen || !std::ranges::contains(named, false)) {
      continue;
    }
    TellChosenBits told{
        .variable = Extended{variable.place},
        .width = static_cast<std::uint32_t>(named.size()),
        .chosen = {}};
    std::size_t end = 0;
    for (std::size_t first = 0; first < named.size(); first = end) {
      end = first + 1;
      while (end < named.size() && named[end] == named[first]) {
        ++end;
      }
      if (named[first]) {
        told.chosen.push_back({.first = first, .width = end - first});
      }
    }
    TellHolding(told, variable.lent.storage, *variable.type);
  }
  named_bits_.clear();
}

void RandomizeCall::Members(
    const ErasedReference& lent, const value::Enumeration& members) {
  members_.insert_or_assign(lent.storage, members);
}

auto RandomizeCall::MembersOf(const ErasedReference& lent) const
    -> const value::Enumeration* {
  const auto it = members_.find(lent.storage);
  return it == members_.end() ? nullptr : &it->second;
}

void RandomizeCall::Declare(
    const ErasedReference& lent, const RandomPart& part, const void* value,
    const value::ValueType& type, bool chosen, ConstraintCycle* cycle,
    const value::Enumeration* members, std::optional<std::int64_t> within,
    std::optional<value::BitPositions> chosen_bits) {
  // What a declaration chooses of the variable is added to what earlier ones
  // of the same storage chose: every bit where it names the whole, and the
  // bits it names otherwise.
  const auto choose = [&](std::size_t v) {
    const auto it = named_bits_.find(v);
    if (!chosen || it == named_bits_.end()) {
      return;
    }
    if (!chosen_bits.has_value()) {
      named_bits_.erase(it);
      return;
    }
    for (std::uint64_t at = chosen_bits->lsb;
         at < chosen_bits->lsb + chosen_bits->width && at < it->second.size();
         ++at) {
      it->second[at] = true;
    }
  };
  const std::size_t index = variables_.size();
  if (const auto [it, added] = variable_at_.try_emplace(lent.storage, index);
      !added) {
    choose(it->second);
    return;
  }
  // A variable a step holds is held from then on.
  const bool random = chosen && !held_.contains(part);
  Variable variable{
      .place = {},
      .lent = lent,
      .type = &type,
      .part = part,
      .cycle = random ? cycle : nullptr,
      .chosen = random,
      .within = within.transform(
          [](std::int64_t at) { return static_cast<std::size_t>(at); })};
  const std::uint32_t width = WidthOf(type);
  TellVariable told{
      .width = width,
      .chosen = random,
      .cyclic = variable.cycle != nullptr,
      .members = std::nullopt,
      .within = variable.within.transform(
          [&](std::size_t array) { return Extended{arrays_[array].place}; })};
  if (random) {
    if (members != nullptr) {
      told.members = EnumerationMembers{*members};
    }
    variable.place = statement_.Tell(told);
  } else {
    variable.place = TellHolding(told, value, type);
  }
  variables_.push_back(std::move(variable));
  if (chosen_bits.has_value()) {
    named_bits_.emplace(index, std::vector<bool>(width, false));
  }
  choose(index);
}

auto RandomizeCall::TellArray(
    const ErasedReference& whole, const RandomPart& part, ArrayResizer resize,
    bool chosen, std::optional<std::int64_t> within, bool joins)
    -> std::int64_t {
  const auto [it, added] = array_at_.try_emplace(whole.storage, arrays_.size());
  if (!added) {
    const RandomArray& known = arrays_[it->second];
    if (joins && known.open && !known.joins_later) {
      throw InternalError(
          "randomize: an array is declared before the objects its elements "
          "name are asked for -- please report this as a bug");
    }
    return static_cast<std::int64_t>(it->second);
  }
  RandomArray array{
      .place = {},
      .whole = whole,
      .part = part,
      .resize = std::move(resize),
      // A size a step holds is held from then on.
      .open = chosen && !held_.contains(part),
      .within = within.transform(
          [](std::int64_t at) { return static_cast<std::size_t>(at); }),
      .size = std::nullopt};
  array.joins_later = joins && array.open;
  const std::uint64_t count = array.resize.count();
  std::uint64_t count_before = count;
  if (array.open) {
    count_before = length_before_.try_emplace(part, count).first->second;
  }
  TellSizedArray told{
      .largest_size = array.resize.max_size,
      .joins_later = array.joins_later,
      .within = std::nullopt,
      .position = 0};
  if (array.within.has_value()) {
    const RandomArray& around = arrays_[*array.within];
    told.within = Extended{around.place};
    const auto& element = std::get<RandomVariablePath::Element>(
        part.path.steps.at(around.part.path.steps.size()));
    told.position = static_cast<std::int64_t>(element.position);
  }
  const std::array inputs{count, count_before};
  array.place = statement_.Tell(told, inputs);
  arrays_.push_back(std::move(array));
  return static_cast<std::int64_t>(arrays_.size() - 1);
}

auto RandomizeCall::DeclareArray(
    const ErasedReference& whole, const RandomPart& part, ArrayResizer resize,
    bool chosen, std::optional<std::int64_t> within) -> std::int64_t {
  return TellArray(whole, part, std::move(resize), chosen, within, false);
}

auto RandomizeCall::JoinsElementsOf(
    const ErasedReference& array, const RandomPart& part, ArrayResizer resize,
    bool chosen, std::optional<std::int64_t> within) -> std::int64_t {
  return TellArray(array, part, std::move(resize), chosen, within, true);
}

auto RandomizeCall::JoinsLater(std::int64_t array) const -> bool {
  for (std::optional<std::size_t> at = static_cast<std::size_t>(array);
       at.has_value(); at = arrays_[*at].within) {
    if (arrays_[*at].joins_later) {
      return true;
    }
  }
  return false;
}

auto RandomizeCall::SizeOf(RandomArray& array) -> Place {
  if (!array.size.has_value()) {
    // What read the array before its size was found open read it as it is now,
    // so the description is stated again with the size open from its start.
    opened_.insert(array.part);
    restate_ = restate_ || array.read_closed;
    array.size = statement_.Tell(TellSizeOf{.array = Extended{array.place}});
  }
  return *array.size;
}

auto RandomizeCall::ArraySize(const ErasedReference& whole, std::size_t count)
    -> std::int64_t {
  const auto it = array_at_.find(whole.storage);
  if (it == array_at_.end() || !arrays_[it->second].open) {
    const std::uint64_t held = count;
    return NumberOf(
        statement_.Tell(TellHeld{.width = kSizeWidth}, std::span(&held, 1)));
  }
  return NumberOf(SizeOf(arrays_[it->second]));
}

auto RandomizeCall::SizeOpen(const ErasedReference& array) -> bool {
  const auto it = array_at_.find(array.storage);
  if (it == array_at_.end() || !arrays_[it->second].open) {
    return false;
  }
  RandomArray& open = arrays_[it->second];
  if (open.size.has_value()) {
    return true;
  }
  if (opened_.contains(open.part)) {
    SizeOf(open);
    return true;
  }
  open.read_closed = true;
  return false;
}

auto RandomizeCall::Holds(const ErasedReference& array, std::int64_t position)
    -> std::int64_t {
  if (!SizeOpen(array)) {
    constexpr std::uint64_t kHeld = 1;
    return NumberOf(
        statement_.Tell(TellHeld{.width = 1}, std::span(&kHeld, 1)));
  }
  return NumberOf(statement_.Tell(
      TellHoldsPosition{.array = ArrayAt(array), .position = position}));
}

auto RandomizeCall::PastStorage(const ErasedReference& array) -> std::int64_t {
  if (!SizeOpen(array)) {
    constexpr std::uint64_t kHeld = 0;
    return NumberOf(
        statement_.Tell(TellHeld{.width = 1}, std::span(&kHeld, 1)));
  }
  return NumberOf(statement_.Tell(TellPastStorage{.array = ArrayAt(array)}));
}

auto RandomizeCall::Unknown(std::int64_t like) -> std::int64_t {
  return NumberOf(statement_.Tell(TellUnconstrained{.like = PlaceOf(like)}));
}

void RandomizeCall::Iterate(const ErasedReference& array) {
  statement_.Tell(TellWaitsForSize{.array = Extended{ArrayAt(array)}});
}

void RandomizeCall::DeclareElementsOf(
    const ErasedReference& array, bool chosen) {
  if (chosen) {
    chosen_elements_.insert(array.storage);
  }
}

void RandomizeCall::EnterIteration(const ErasedReference& array) {
  iterating_.push_back(array.storage);
}

void RandomizeCall::LeaveIteration() {
  iterating_.pop_back();
}

void RandomizeCall::EnterAssumption(std::int64_t term, std::int64_t value) {
  assumed_.push_back(Assumed{.value = PlaceOf(term), .is = PlaceOf(value)});
}

void RandomizeCall::LeaveAssumption() {
  assumed_.pop_back();
}

auto RandomizeCall::PastEndFails(const ErasedReference& array) const -> bool {
  if (!chosen_elements_.contains(array.storage)) {
    return false;
  }
  if (std::ranges::contains(iterating_, array.storage)) {
    return true;
  }
  const auto it = array_at_.find(array.storage);
  if (it == array_at_.end()) {
    return true;
  }
  const RandomArray& sized = arrays_[it->second];
  return !sized.size.has_value() && !held_.contains(sized.part);
}

void RandomizeCall::Restart() {
  statement_ = runtime_->Descriptions().Begin();
  variables_.clear();
  variable_at_.clear();
  arrays_.clear();
  array_at_.clear();
  declared_at_.clear();
  storage_at_.clear();
  other_array_at_.clear();
  named_bits_.clear();
  members_.clear();
  chosen_elements_.clear();
  iterating_.clear();
  assumed_.clear();
  restate_ = false;
  reaches_.clear();
  if (listed_.has_value()) {
    listed_->clear();
  }
}

auto RandomizeCall::Computation() -> std::int64_t {
  return NumberOf(statement_.Tell(TellComputation{}));
}

void RandomizeCall::ComputationReads(
    std::int64_t computation, std::int64_t term) {
  statement_.Tell(
      TellComputationReads{
          .computation = Extended{PlaceOf(computation)},
          .value = PlaceOf(term)});
}

auto RandomizeCall::ComputationReady(std::int64_t computation) -> bool {
  return Ask(Question::kComputationReady, computation) != 0;
}

auto RandomizeCall::ComputationUnknown(
    std::int64_t computation, std::int64_t width) -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellComputationUnknown{
          .computation = PlaceOf(computation),
          .width = static_cast<std::uint32_t>(width)}));
}

auto RandomizeCall::Known(std::int64_t term) -> bool {
  return Ask(Question::kKnown, term) != 0;
}

auto RandomizeCall::UnnamedPart(std::int64_t why, std::int64_t width)
    -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellUnnamedPart{
          .why = PlaceOf(why), .width = static_cast<std::uint32_t>(width)}));
}

void RandomizeCall::Fail(const EvaluationError& error) {
  if (EndsTheRun(error.kind)) {
    const base::SourceLocationScope bound(error.at);
    throw SimulationError(MessageOf(error.kind));
  }
  failed_ = true;
  runtime_->Diagnostic().ReportAt(
      error.at, Severity::kError, MessageOf(error.kind));
}

auto RandomizeCall::ReopenDrawnAhead() -> bool {
  for (const RandomPart& part : drawn_ahead_) {
    held_.erase(part);
  }
  return !std::exchange(drawn_ahead_, {}).empty();
}

auto RandomizeCall::VariableToldAt(Place place) const -> const Variable& {
  const std::optional<std::size_t> v = IndexToldAt(variables_, place);
  if (!v.has_value()) {
    throw InternalError(
        "randomize: an answer names a variable the call never told -- please "
        "report this as a bug");
  }
  return variables_[*v];
}

auto RandomizeCall::ArrayToldAt(Place place) const
    -> std::optional<std::size_t> {
  return IndexToldAt(arrays_, place);
}

auto RandomizeCall::CyclesOf(const PreparedStatement& prepared)
    -> CyclesByPlace {
  CyclesByPlace cycles;
  for (const auto& [place, signature] : prepared.CycleSignatures()) {
    ConstraintCycle* const cycle = VariableToldAt(place).cycle;
    if (compared_cycles_.insert(cycle).second) {
      cycle->ConstrainedBy(signature, draws_.Generator());
    }
    cycles.emplace_back(place, cycle);
  }
  return cycles;
}

auto RandomizeCall::Outcome() -> StatementOutcome {
  const PreparedStatement prepared = statement_.Prepare(draws_.Work());
  const std::optional<StatementOutcome>& settled = prepared.Settled();
  if (settled.has_value() && !std::holds_alternative<NoAnswer>(*settled)) {
    return *settled;
  }
  // The constraints on a cyclic variable have changed also where the call then
  // has no answer (LRM 18.4.2).
  const CyclesByPlace cycles = CyclesOf(prepared);
  return settled.has_value() ? *settled : prepared.Draw(draws_, cycles);
}

auto RandomizeCall::NextStep() -> bool {
  const base::SourceLocationScope bound(written_at_);
  if constexpr (kKeepsStatistics) {
    under_way_->Stated(statement_.OpenBits());
  }
  if (failed_) {
    return false;
  }
  const bool step =
      restate_ ||
      std::visit(
          Overloaded{
              [&](const StatementFails& fails) {
                if (ReopenDrawnAhead()) {
                  return true;
                }
                Fail(fails.error);
                return false;
              },
              [](const PartIsUnplaced& unplaced) -> bool {
                throw SimulationError(
                    "'{}' names a part of a random variable at a position the "
                    "call chooses",
                    unplaced.construct);
              },
              [](const OrderedInACircle& circle) -> bool {
                throw SimulationError("{}", circle.message);
              },
              [&](const NoAnswer&) {
                failed_ = !ReopenDrawnAhead();
                return !failed_;
              },
              [&](const GrowArrays& grows) {
                std::vector<std::pair<std::size_t, std::uint64_t>> counts;
                for (const auto& [place, count] : grows.counts) {
                  const std::size_t array = ArrayToldAt(place).value();
                  SnapshotOutermost(array);
                  counts.emplace_back(array, count);
                }
                ResizeArrays(std::move(counts));
                return true;
              },
              [&](const HoldJoiningSizes&) {
                for (const RandomArray& array : arrays_) {
                  if (array.joins_later) {
                    held_.insert(array.part);
                  }
                }
                return true;
              },
              [&](const HoldValues& holds) {
                for (const Place place : holds.drawn_ahead) {
                  const std::optional<std::size_t> sized = ArrayToldAt(place);
                  drawn_ahead_.push_back(
                      sized.has_value() ? arrays_[*sized].part
                                        : VariableToldAt(place).part);
                }
                Hold(holds.values);
                return true;
              },
              [&](Answered&& answered) {
                // A size past what its array holds chose no value for the
                // elements past it yet.
                if (std::ranges::any_of(
                        CountsOf(answered.values.bits), [&](const auto& sized) {
                          return sized.second >
                                 arrays_[sized.first].resize.count();
                        })) {
                  Hold(answered.values);
                  return true;
                }
                answer_ = std::move(answered).values;
                return false;
              }},
          Outcome());
  if (step) {
    Restart();
  }
  return step;
}

void RandomizeCall::SnapshotOutermost(std::size_t array) {
  while (arrays_[array].within.has_value()) {
    array = *arrays_[array].within;
  }
  const RandomArray& outermost = arrays_[array];
  if (snapshotted_.insert(outermost.whole.storage).second) {
    undo_.push_back(outermost.resize.snapshot());
  }
}

void RandomizeCall::ResizeArrays(
    std::vector<std::pair<std::size_t, std::uint64_t>> counts) {
  const base::SourceLocationScope bound(written_at_);
  // An array is declared before the arrays within it, so the last declared
  // is resized first.
  std::ranges::sort(counts, std::ranges::greater{}, [](const auto& resized) {
    return resized.first;
  });
  for (const auto& [array, count] : counts) {
    if (count > draws_.Work().NodeBudget()) {
      throw SimulationError::LimitOfTheTool(
          "the constraints allow a random array {} elements long, past what "
          "the run can count",
          count);
    }
    arrays_[array].resize.resize(static_cast<std::size_t>(count));
  }
}

auto RandomizeCall::CountsOf(std::span<const ChosenBits> drawn) const
    -> std::vector<std::pair<std::size_t, std::uint64_t>> {
  std::vector<std::pair<std::size_t, std::uint64_t>> counts;
  for (const ChosenBits& chosen : drawn) {
    if (const auto array = ArrayToldAt(chosen.variable)) {
      counts.emplace_back(*array, chosen.value.front());
    }
  }
  return counts;
}

void RandomizeCall::Write(std::span<const ChosenBits> drawn) {
  std::vector<const ChosenBits*> in_order;
  in_order.reserve(drawn.size());
  for (const ChosenBits& chosen : drawn) {
    if (!ArrayToldAt(chosen.variable).has_value()) {
      in_order.push_back(&chosen);
    }
  }
  const auto place = [](const ChosenBits* chosen) {
    return chosen->variable.at;
  };
  std::ranges::stable_sort(in_order, {}, place);
  std::vector<std::byte> room;
  for (auto at = in_order.begin(); at != in_order.end();) {
    const Variable& variable = VariableToldAt((*at)->variable);
    const std::uint32_t width = WidthOf(*variable.type);
    // Bits that are the whole of the variable are its value.
    if ((*at)->bits.width == width) {
      WriteBits(
          variable.lent, *variable.type,
          value::ConstIntegralView{
              .value = (*at)->value, .unknown = {}, .width = width},
          room);
      ++at;
      continue;
    }
    Planes planes = ReadPlanes(variable.lent.storage, *variable.type);
    for (; at != in_order.end() && (*at)->variable == variable.place; ++at) {
      const ChosenBits& chosen = **at;
      value::Insert(
          value::IntegralView{
              .value = planes.value, .unknown = planes.unknown, .width = width},
          value::ConstIntegralView{
              .value = chosen.value, .unknown = {}, .width = chosen.bits.width},
          static_cast<std::int64_t>(chosen.bits.first));
    }
    WriteBits(
        variable.lent, *variable.type,
        value::ConstIntegralView{
            .value = planes.value, .unknown = planes.unknown, .width = width},
        room);
  }
}

void RandomizeCall::Hold(const ChosenValues& drawn) {
  for (const ChosenBits& chosen : drawn.bits) {
    if (const auto array = ArrayToldAt(chosen.variable)) {
      SnapshotOutermost(*array);
      held_.insert(arrays_[*array].part);
      continue;
    }
    const Variable& variable = VariableToldAt(chosen.variable);
    held_.insert(variable.part);
    if (variable.within.has_value()) {
      SnapshotOutermost(*variable.within);
    } else {
      undo_.emplace_back(
          [lent = variable.lent, type = variable.type,
           before = ReadPlanes(variable.lent.storage, *variable.type)] {
            std::vector<std::byte> room;
            WriteBits(
                lent, *type,
                value::ConstIntegralView{
                    .value = before.value,
                    .unknown = before.unknown,
                    .width = WidthOf(*type)},
                room);
          });
    }
  }
  Write(drawn.bits);
  for (const CycleTaken& taken : drawn.cycles) {
    held_cycles_.emplace_back(
        VariableToldAt(taken.variable).cycle, taken.position);
  }
  ResizeArrays(CountsOf(drawn.bits));
}

void RandomizeCall::Abandon() {
  under_way_->Failed();
  for (const std::function<void()>& undo : std::views::reverse(undo_)) {
    undo();
  }
  undo_.clear();
  snapshotted_.clear();
  // A cycle has given the value it held, though the call failed on it, or every
  // later call would be given it again and fail again (LRM 18.4.2).
  for (const auto& [cycle, value] : held_cycles_) {
    cycle->Take(value, draws_.Generator());
  }
}

void RandomizeCall::Commit() {
  Write(answer_.bits);
  for (const auto& [cycle, value] : held_cycles_) {
    cycle->Take(value, draws_.Generator());
  }
  for (const CycleTaken& taken : answer_.cycles) {
    VariableToldAt(taken.variable)
        .cycle->Take(taken.position, draws_.Generator());
  }
  // An element the call dropped, in its answer or in a step, is gone, and one
  // the array holds at its position later is a new element (LRM 18.4). The
  // cycles a dropped element ran through are forgotten once nothing above
  // takes from them. An array ends the call holding the count drawn for its
  // size, or what it holds now where the call draws none.
  std::vector<std::pair<std::size_t, std::uint64_t>> counts =
      CountsOf(answer_.bits);
  for (const RandomArray& array : arrays_) {
    if (array.open && !array.size.has_value()) {
      array.part.owner->ForgetFrom(array.part.path, array.resize.count());
    }
  }
  for (const auto& [array, count] : counts) {
    const RandomPart& part = arrays_[array].part;
    part.owner->ForgetFrom(part.path, count);
  }
  ResizeArrays(std::move(counts));
}

auto RandomizeCall::Named(
    const ErasedReference& lent, const void* value,
    const value::ValueType& type) -> std::int64_t {
  if (const auto it = variable_at_.find(lent.storage);
      it != variable_at_.end()) {
    return NumberOf(variables_[it->second].place);
  }
  // Every variable the call may choose is declared before a constraint names
  // one, so this is a state variable (LRM 18.3).
  return Constant(value, type);
}

auto RandomizeCall::Constant(const void* value, const value::ValueType& type)
    -> std::int64_t {
  return NumberOf(TellHolding(TellHeld{.width = WidthOf(type)}, value, type));
}

auto RandomizeCall::NoObject(base::SourceLocation at) -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellNoValue{
          .kind = EvaluationErrorKind::kNullObject, .at = WrittenPlace{at}}));
}

auto RandomizeCall::NoInterface(base::SourceLocation at) -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellNoValue{
          .kind = EvaluationErrorKind::kNullInterface,
          .at = WrittenPlace{at}}));
}

auto RandomizeCall::NoElement(base::SourceLocation at) -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellNoValue{
          .kind = EvaluationErrorKind::kNoElement, .at = WrittenPlace{at}}));
}

auto RandomizeCall::WrongTag(base::SourceLocation at) -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellNoValue{
          .kind = EvaluationErrorKind::kWrongTag, .at = WrittenPlace{at}}));
}

auto RandomizeCall::Unary(StatedUnary op, std::int64_t a) -> std::int64_t {
  return NumberOf(statement_.Tell(TellUnary{.op = op, .a = PlaceOf(a)}));
}

auto RandomizeCall::Binary(BinaryOperator op, std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return NumberOf(
      statement_.Tell(TellBinary{.op = op, .a = PlaceOf(a), .b = PlaceOf(b)}));
}

auto RandomizeCall::Negate(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kNegate, a);
}

auto RandomizeCall::BitwiseNot(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kBitwiseNot, a);
}

auto RandomizeCall::ReduceAnd(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kReduceAnd, a);
}

auto RandomizeCall::ReduceOr(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kReduceOr, a);
}

auto RandomizeCall::ReduceXor(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kReduceXor, a);
}

auto RandomizeCall::LogicalNot(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kLogicalNot, a);
}

auto RandomizeCall::CountOnes(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kCountOnes, a);
}

auto RandomizeCall::CeilingLog2(std::int64_t a) -> std::int64_t {
  return Unary(StatedUnary::kCeilingLog2, a);
}

auto RandomizeCall::Add(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kAdd, a, b);
}

auto RandomizeCall::Subtract(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kSubtract, a, b);
}

auto RandomizeCall::Multiply(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kMultiply, a, b);
}

auto RandomizeCall::Divide(std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return Binary(
      is_signed ? BinaryOperator::kDivideSigned : BinaryOperator::kDivide, a,
      b);
}

auto RandomizeCall::Remainder(std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return Binary(
      is_signed ? BinaryOperator::kRemainderSigned : BinaryOperator::kRemainder,
      a, b);
}

auto RandomizeCall::BitwiseAnd(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kAnd, a, b);
}

auto RandomizeCall::BitwiseOr(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kOr, a, b);
}

auto RandomizeCall::BitwiseXor(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kXor, a, b);
}

auto RandomizeCall::ShiftLeft(std::int64_t a, std::int64_t amount)
    -> std::int64_t {
  return Binary(BinaryOperator::kShiftLeft, a, amount);
}

auto RandomizeCall::ShiftRight(
    std::int64_t a, std::int64_t amount, bool arithmetic) -> std::int64_t {
  return Binary(
      arithmetic ? BinaryOperator::kShiftRightSigned
                 : BinaryOperator::kShiftRight,
      a, amount);
}

auto RandomizeCall::Equal(std::int64_t a, std::int64_t b) -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellEqual{.a = PlaceOf(a), .b = PlaceOf(b), .assuming = assumed_}));
}

auto RandomizeCall::Less(std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return Binary(
      is_signed ? BinaryOperator::kLessSigned : BinaryOperator::kLess, a, b);
}

auto RandomizeCall::LogicalAnd(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kLogicalAnd, a, b);
}

auto RandomizeCall::LogicalOr(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Binary(BinaryOperator::kLogicalOr, a, b);
}

auto RandomizeCall::Concatenate(std::int64_t high, std::int64_t low)
    -> std::int64_t {
  return Binary(BinaryOperator::kConcatenate, high, low);
}

auto RandomizeCall::Select(
    std::int64_t condition, std::int64_t then_term, std::int64_t else_term)
    -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellSelect{
          .condition = PlaceOf(condition),
          .then_value = PlaceOf(then_term),
          .else_value = PlaceOf(else_term)}));
}

auto RandomizeCall::Membership(std::int64_t of) -> std::int64_t {
  return NumberOf(
      statement_.Tell(TellMembership{.of = PlaceOf(of), .assuming = assumed_}));
}

void RandomizeCall::MembershipValue(
    std::int64_t membership, std::int64_t value, std::int64_t present) {
  statement_.Tell(
      TellMembershipValue{
          .membership = Extended{PlaceOf(membership)},
          .value = PlaceOf(value),
          .present = PlaceOf(present),
          .assuming = assumed_});
}

auto RandomizeCall::MembershipHolds(std::int64_t membership) -> std::int64_t {
  return NumberOf(
      statement_.Tell(TellMembershipHolds{.membership = PlaceOf(membership)}));
}

auto RandomizeCall::Resize(std::int64_t a, std::int64_t width, bool sign_extend)
    -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellResize{
          .a = PlaceOf(a),
          .width = static_cast<std::uint32_t>(width),
          .sign_extend = sign_extend}));
}

auto RandomizeCall::Slice(
    std::int64_t a, std::int64_t position, std::int64_t width) -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellSlice{
          .a = PlaceOf(a),
          .position = PlaceOf(position),
          .width = static_cast<std::uint32_t>(width)}));
}

auto RandomizeCall::ReverseBlocks(std::int64_t a, std::int64_t block)
    -> std::int64_t {
  return NumberOf(
      statement_.Tell(TellReverseBlocks{.a = PlaceOf(a), .block = block}));
}

auto RandomizeCall::Chooses(std::int64_t term) -> bool {
  return Ask(Question::kChooses, term) != 0;
}

auto RandomizeCall::HeldValue(std::int64_t term) -> std::int64_t {
  return Ask(Question::kHeldValue, term);
}

auto RandomizeCall::DeclaredAt(const ErasedReference& declared) -> Place {
  const auto it = declared_at_.find(declared.storage);
  return it != declared_at_.end()
             ? it->second
             : declared_at_
                   .emplace(declared.storage, statement_.Tell(TellStorage{}))
                   .first->second;
}

auto RandomizeCall::StorageAt(const ErasedReference& storage) -> Place {
  if (const auto it = variable_at_.find(storage.storage);
      it != variable_at_.end()) {
    return variables_[it->second].place;
  }
  const auto it = storage_at_.find(storage.storage);
  return it != storage_at_.end()
             ? it->second
             : storage_at_
                   .emplace(storage.storage, statement_.Tell(TellStorage{}))
                   .first->second;
}

auto RandomizeCall::ArrayAt(const ErasedReference& array) -> Place {
  if (const auto it = array_at_.find(array.storage); it != array_at_.end()) {
    return arrays_[it->second].place;
  }
  const auto it = other_array_at_.find(array.storage);
  return it != other_array_at_.end()
             ? it->second
             : other_array_at_
                   .emplace(array.storage, statement_.Tell(TellStorage{}))
                   .first->second;
}

auto RandomizeCall::PrimaryBits(
    std::int64_t first, std::int64_t count, const ErasedReference& declared,
    const ErasedReference& storage) -> std::int64_t {
  const Place declared_at = DeclaredAt(declared);
  const Place storage_at = StorageAt(storage);
  return NumberOf(statement_.Tell(
      TellPrimaryBits{
          .declared = declared_at,
          .storage = storage_at,
          .bits = BitRun{
              .first = static_cast<std::uint64_t>(first),
              .width = static_cast<std::uint64_t>(count)}}));
}

auto RandomizeCall::PrimarySize(
    const ErasedReference& declared, const ErasedReference& array)
    -> std::int64_t {
  const Place declared_at = DeclaredAt(declared);
  const Place array_at = ArrayAt(array);
  return NumberOf(statement_.Tell(
      TellPrimarySize{.declared = declared_at, .array = array_at}));
}

auto RandomizeCall::PrimaryElements(
    const ErasedReference& declared, const ErasedReference& array)
    -> std::int64_t {
  const Place declared_at = DeclaredAt(declared);
  const Place array_at = ArrayAt(array);
  return NumberOf(statement_.Tell(
      TellPrimaryElements{.declared = declared_at, .array = array_at}));
}

auto RandomizeCall::PrimaryEveryPart(const ErasedReference& declared)
    -> std::int64_t {
  const Place declared_at = DeclaredAt(declared);
  return NumberOf(
      statement_.Tell(TellPrimaryEveryPart{.declared = declared_at}));
}

auto RandomizeCall::PrimaryNoPart() -> std::int64_t {
  return NumberOf(statement_.Tell(TellPrimaryNoPart{}));
}

auto RandomizeCall::PrimaryPlacedBy(std::int64_t position) -> std::int64_t {
  return NumberOf(
      statement_.Tell(TellPrimaryPlacedBy{.position = PlaceOf(position)}));
}

void RandomizeCall::PrimaryMayBe(std::int64_t placed, std::int64_t part) {
  statement_.Tell(
      TellPrimaryMayBe{
          .placed = Extended{PlaceOf(placed)}, .part = PlaceOf(part)});
}

auto RandomizeCall::Admits(std::int64_t guard) -> bool {
  return Ask(Question::kAdmits, guard) != 0;
}

auto RandomizeCall::HeldAs(std::int64_t term, bool truth) -> bool {
  return Ask(truth ? Question::kHeldTrue : Question::kHeldFalse, term) != 0;
}

auto RandomizeCall::Unselected(std::int64_t condition, bool truth) -> bool {
  return Ask(truth ? Question::kUnselectedByTrue : Question::kUnselectedByFalse,
             condition) != 0;
}

void RandomizeCall::Require(std::int64_t condition) {
  statement_.Tell(TellRequire{.condition = PlaceOf(condition)});
}

void RandomizeCall::Prefer(
    std::int64_t condition, std::span<const std::int64_t> named) {
  statement_.Tell(
      TellPrefer{.condition = PlaceOf(condition), .named = PlacesOf(named)});
}

void RandomizeCall::DisableSoft(std::int64_t target, std::int64_t guard) {
  statement_.Tell(
      TellDisableSoft{.target = PlaceOf(target), .guard = PlaceOf(guard)});
}

void RandomizeCall::SolveBefore(std::int64_t before, std::int64_t after) {
  statement_.Tell(
      TellSolveBefore{.before = PlaceOf(before), .after = PlaceOf(after)});
}

auto RandomizeCall::Distribution(std::int64_t subject, bool is_signed)
    -> std::int64_t {
  return NumberOf(statement_.Tell(
      TellDistribution{.subject = PlaceOf(subject), .is_signed = is_signed}));
}

void RandomizeCall::DistributionItem(
    std::int64_t distribution, std::int64_t low, std::int64_t high,
    std::int64_t weight, bool per_value) {
  statement_.Tell(
      TellDistributionItem{
          .distribution = Extended{PlaceOf(distribution)},
          .low = PlaceOf(low),
          .high = PlaceOf(high),
          .weight = PlaceOf(weight),
          .per_value = per_value});
}

void RandomizeCall::DistributionDefault(
    std::int64_t distribution, std::int64_t weight) {
  statement_.Tell(
      TellDistributionDefault{
          .distribution = Extended{PlaceOf(distribution)},
          .weight = PlaceOf(weight)});
}

void RandomizeCall::DistributionRequire(
    std::int64_t distribution, std::int64_t guard) {
  statement_.Tell(
      TellDistributionRequire{
          .distribution = PlaceOf(distribution), .guard = PlaceOf(guard)});
}

void RandomizeCall::DistributionPrefer(
    std::int64_t distribution, std::int64_t guard,
    std::span<const std::int64_t> named) {
  statement_.Tell(
      TellDistributionPrefer{
          .distribution = PlaceOf(distribution),
          .guard = PlaceOf(guard),
          .named = PlacesOf(named)});
}

auto RandomizeCall::UniqueSet() -> std::int64_t {
  return NumberOf(statement_.Tell(TellUniqueSet{}));
}

void RandomizeCall::UniqueMember(
    std::int64_t set, std::int64_t term, std::int64_t present) {
  statement_.Tell(
      TellUniqueMember{
          .set = Extended{PlaceOf(set)},
          .value = PlaceOf(term),
          .present = PlaceOf(present)});
}

void RandomizeCall::UniqueRequire(std::int64_t set, std::int64_t guard) {
  statement_.Tell(
      TellUniqueRequire{.set = PlaceOf(set), .guard = PlaceOf(guard)});
}

void RandomizeCall::AddNested(const value::ObjectRef& nested) {
  GcObject* root = ObjectRootOf(nested);
  reaches_[stating_].push_back(root);
  if (root == ObjectRootOf(object_)) {
    return;
  }
  for (const value::ObjectRef& known : nested_) {
    if (ObjectRootOf(known) == root) {
      return;
    }
  }
  nested_.push_back(nested);
}

auto RandomizeCall::ConstrainingOrder() const -> std::vector<GcObject*> {
  // From the highest ranked down: an object, then what its handles reach,
  // the last declared first, each object where it is first met, which is
  // where it ranks highest. The scope of `std::randomize()` is no object and
  // states nothing of its own, and what it reaches is reached all the same.
  std::vector<GcObject*> order;
  std::unordered_set<GcObject*> met;
  std::vector<GcObject*> pending{ObjectRootOf(object_)};
  while (!pending.empty()) {
    GcObject* const at = pending.back();
    pending.pop_back();
    if (!met.insert(at).second) {
      continue;
    }
    if (at != nullptr) {
      order.push_back(at);
    }
    if (const auto it = reaches_.find(at); it != reaches_.end()) {
      std::ranges::copy(it->second, std::back_inserter(pending));
    }
  }
  std::ranges::reverse(order);
  return order;
}

}  // namespace lyra::runtime
