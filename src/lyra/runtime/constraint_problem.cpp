#include "lyra/runtime/constraint_problem.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_answers.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

[[noreturn]] void FailNotIntegral() {
  throw InternalError(
      "ConstraintProblem: a constraint reads a value that is not integral -- "
      "please report this as a bug");
}

[[noreturn]] void FailNeverMade() {
  throw InternalError(
      "ConstraintProblem: a term that was never made -- please report this as "
      "a bug");
}

[[noreturn]] void FailNoValue() {
  throw InternalError(
      "ConstraintProblem: a term with no value is read -- please report this "
      "as a bug");
}

auto IntegralTypeOf(const value::ValueType& type)
    -> const value::IntegralValueType& {
  const value::IntegralValueType* integral = type.AsIntegral();
  if (integral == nullptr) {
    FailNotIntegral();
  }
  return *integral;
}

auto WidthOf(const value::ValueType& type) -> std::uint32_t {
  return static_cast<std::uint32_t>(IntegralTypeOf(type).Shape().width);
}

auto HoldsUnknown(const value::ConstIntegralView& value) -> bool {
  return std::ranges::any_of(
      value.unknown, [](std::uint64_t word) { return word != 0; });
}

// Each member of `members` in declared order; none for a member holding x or z,
// which no constraint gives a variable (LRM 18.3).
auto TermValuesOf(const value::Enumeration& members)
    -> std::vector<std::optional<TermValue>> {
  std::vector<std::optional<TermValue>> out;
  out.reserve(members.Count());
  for (std::size_t position = 0; position < members.Count(); ++position) {
    const value::ConstIntegralView member = members.MemberAt(position);
    out.push_back(
        HoldsUnknown(member) ? std::nullopt
                             : std::optional(TermValue(
                                   member.value.begin(), member.value.end())));
  }
  return out;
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

// Storage for one value of a type the problem knows only at run time, ended
// when it goes.
class Scratch {
 public:
  explicit Scratch(const value::ValueType& type)
      : type_(&type), bytes_(type.Size() + type.Align()) {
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
    void* at = bytes_.data();
    std::size_t space = bytes_.size();
    return std::align(type_->Align(), type_->Size(), at, space);
  }
  void MarkBuilt() {
    built_ = true;
  }

 private:
  const value::ValueType* type_;
  std::vector<std::byte> bytes_;
  bool built_ = false;
};

// Writes `planes` into the storage `lent` names, of the integral type `type`,
// as an assignment is written.
void WritePlanes(
    const ErasedReference& lent, const value::ValueType& type,
    const Planes& planes) {
  const std::uint32_t width = WidthOf(type);
  const value::ValueOperations operations = IntegralOperationsOf(type);
  Scratch value(type);
  operations.functions->read_from_stream(
      operations,
      value::ConstIntegralView{
          .value = planes.value, .unknown = planes.unknown, .width = width},
      0, width, value.Address());
  value.MarkBuilt();
  WriteLaidOutThrough(lent, type, value.Address());
}

// The variables the source declares that a primary may lie in: the one it names
// a part of, each one a part the call places may turn out to be of, or none.
auto DeclaredOf(const ConstraintPrimary& primary) -> std::vector<const void*> {
  using Declared = std::vector<const void*>;
  return std::visit(
      Overloaded{
          [](const BitsOfStorage& s) { return Declared{s.declared}; },
          [](const SizeOfArray& s) { return Declared{s.declared}; },
          [](const ElementsOfArray& s) { return Declared{s.declared}; },
          [](const EveryPartOfVariable& s) { return Declared{s.declared}; },
          [](const PartPlacedByCall& s) { return s.declared; },
          [](const NoPart&) { return Declared{}; }},
      primary);
}

}  // namespace

auto ConstraintProblem::Overlaps(
    const ConstraintPrimary& a, const ConstraintPrimary& b) const -> bool {
  const std::vector<const void*> declared = DeclaredOf(b);
  if (std::ranges::none_of(DeclaredOf(a), [&](const void* variable) {
        return std::ranges::contains(declared, variable);
      })) {
    return false;
  }
  return std::visit(
      Overloaded{
          [&](const BitsOfStorage& x) {
            return std::visit(
                Overloaded{
                    [&](const BitsOfStorage& y) {
                      return x.storage == y.storage &&
                             x.bits.lsb < y.bits.lsb + y.bits.width &&
                             y.bits.lsb < x.bits.lsb + x.bits.width;
                    },
                    [](const SizeOfArray&) { return false; },
                    [&](const ElementsOfArray& y) {
                      return HoldsElement(y.array, x.storage);
                    },
                    [](const EveryPartOfVariable&) { return true; },
                    [](const PartPlacedByCall&) { return true; },
                    [](const NoPart&) { return false; }},
                b);
          },
          [&](const SizeOfArray& x) {
            return std::visit(
                Overloaded{
                    [](const BitsOfStorage&) { return false; },
                    [&](const SizeOfArray& y) { return x.array == y.array; },
                    [&](const ElementsOfArray& y) {
                      return HoldsArray(y.array, x.array);
                    },
                    [](const EveryPartOfVariable&) { return true; },
                    [](const PartPlacedByCall&) { return true; },
                    [](const NoPart&) { return false; }},
                b);
          },
          [&](const ElementsOfArray& x) {
            return std::visit(
                Overloaded{
                    [&](const BitsOfStorage& y) {
                      return HoldsElement(x.array, y.storage);
                    },
                    [&](const SizeOfArray& y) {
                      return HoldsArray(x.array, y.array);
                    },
                    [&](const ElementsOfArray& y) {
                      return x.array == y.array ||
                             HoldsArray(x.array, y.array) ||
                             HoldsArray(y.array, x.array);
                    },
                    [](const EveryPartOfVariable&) { return true; },
                    [](const PartPlacedByCall&) { return true; },
                    [](const NoPart&) { return false; }},
                b);
          },
          [](const EveryPartOfVariable&) { return true; },
          [](const PartPlacedByCall&) { return true; },
          [](const NoPart&) { return false; }},
      a);
}

auto ConstraintProblem::HoldsElement(
    const void* array, const void* storage) const -> bool {
  const auto it = array_at_.find(array);
  if (it == array_at_.end()) {
    return false;
  }
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    if (LiesWithin(a, it->second) &&
        std::ranges::any_of(arrays_[a].elements, [&](std::size_t v) {
          return variables_[v].lent.storage == storage;
        })) {
      return true;
    }
  }
  return false;
}

auto ConstraintProblem::HoldsArray(const void* outer, const void* inner) const
    -> bool {
  const auto at_outer = array_at_.find(outer);
  const auto at_inner = array_at_.find(inner);
  return at_outer != array_at_.end() && at_inner != array_at_.end() &&
         at_outer->second != at_inner->second &&
         LiesWithin(at_inner->second, at_outer->second);
}

const abi::ObjectDefinition ConstraintProblem::kDefinition =
    LibraryObjectDefinition<ConstraintProblem>();

ConstraintProblem::ConstraintProblem(
    RuntimeEffects& runtime, DrawRng& generator, value::ObjectRef object,
    bool listed, base::SourceLocation at)
    : GcObject(kDefinition),
      under_way_(std::in_place, at),
      runtime_(&runtime),
      work_(runtime.Randomize().WorkOfACall()),
      written_at_(at),
      generator_(&generator),
      object_(std::move(object)),
      stating_(ObjectRootOf(object_)) {
  if (listed) {
    listed_.emplace();
  }
}

ConstraintProblem::ConstraintProblem(
    RuntimeEffects& runtime, DrawRng& generator, base::SourceLocation at)
    : GcObject(kDefinition),
      runtime_(&runtime),
      work_(runtime.Randomize().WorkOfACall()),
      written_at_(at),
      generator_(&generator) {
}

ConstraintProblem::~ConstraintProblem() = default;

auto ConstraintProblem::Stated(std::int64_t term) const -> const StatedTerm& {
  if (term < 0 || static_cast<std::size_t>(term) >= stated_.size()) {
    FailNeverMade();
  }
  return stated_[static_cast<std::size_t>(term)];
}

auto ConstraintProblem::IsEvaluated(std::int64_t term) const -> bool {
  return !std::holds_alternative<EvaluationError>(Stated(term));
}

auto ConstraintProblem::NumberOf(std::int64_t term) const
    -> std::optional<std::uint64_t> {
  return std::visit(
      Overloaded{
          [&](const TermId& id) -> std::optional<std::uint64_t> {
            const auto words = terms_.ConstantOf(id);
            if (!words.has_value() || words->size() > 1) {
              return std::nullopt;
            }
            return words->front();
          },
          [](const HeldNumber& held) -> std::optional<std::uint64_t> {
            return held.number;
          },
          [](const EvaluationError&) -> std::optional<std::uint64_t> {
            return std::nullopt;
          }},
      Stated(term));
}

auto ConstraintProblem::Value(std::int64_t term) -> TermId {
  const TermId value = std::visit(
      Overloaded{
          [](const TermId& id) { return id; },
          [&](const HeldNumber& held) {
            return terms_.Constant(std::span(&held.number, 1), held.width);
          },
          [](const EvaluationError&) -> TermId { FailNoValue(); }},
      Stated(term));
  // Kept, so that a number read often is looked up among the terms once.
  stated_[static_cast<std::size_t>(term)] = value;
  return value;
}

auto ConstraintProblem::Truth(std::int64_t term) -> TermId {
  return terms_.AnyBit(Value(term));
}

auto ConstraintProblem::Make(StatedTerm stated) -> std::int64_t {
  stated_.push_back(std::move(stated));
  return static_cast<std::int64_t>(stated_.size() - 1);
}

auto ConstraintProblem::MakeLeaf(std::uint32_t width, LeafMeaning meaning)
    -> LeafId {
  const LeafId leaf = terms_.Leaf(width);
  meanings_.push_back(std::move(meaning));
  return leaf;
}

auto ConstraintProblem::AwaitedAt(LeafId leaf) const -> const AwaitedValue* {
  return std::get_if<AwaitedValue>(&meanings_[leaf.at]);
}

auto ConstraintProblem::Unevaluated(std::initializer_list<std::int64_t> terms)
    const -> std::optional<std::int64_t> {
  return Unevaluated(std::span<const std::int64_t>(terms.begin(), terms.end()));
}

auto ConstraintProblem::Unevaluated(std::span<const std::int64_t> terms) const
    -> std::optional<std::int64_t> {
  const auto found = std::ranges::find_if(
      terms, [&](std::int64_t term) { return !IsEvaluated(term); });
  if (found == terms.end()) {
    return std::nullopt;
  }
  return *found;
}

auto ConstraintProblem::UnevaluatedUnlessDecided(
    std::initializer_list<std::int64_t> terms) -> std::optional<std::int64_t> {
  const std::optional<std::int64_t> error = Unevaluated(terms);
  if (!error.has_value()) {
    return std::nullopt;
  }
  for (const std::int64_t term : terms) {
    const auto* value = std::get_if<TermId>(&Stated(term));
    if (value == nullptr) {
      continue;
    }
    // A size the text names is a random variable, whose value a guard is not
    // evaluated by (LRM 18.5.12).
    const std::vector<LeafId> named = terms_.LeavesNamed(std::span(value, 1));
    for (const LeafId leaf : terms_.LeavesRead(std::span(value, 1))) {
      const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at]);
      if (part != nullptr && !std::ranges::contains(named, leaf)) {
        arrays_[variables_[part->variable].size_of.value()].awaited = true;
      }
    }
  }
  return error;
}

// One error is reported, the first the last statement meets, which is all the
// clause asks of a guard that evaluates to one (LRM 18.5.12). One an earlier
// statement meets is met at values a step has yet to choose, which are not the
// values the constraint reads (LRM 18.5.11).
void ConstraintProblem::Unstated(std::int64_t term) {
  const auto* error = std::get_if<EvaluationError>(&Stated(term));
  if (error == nullptr) {
    throw InternalError(
        "ConstraintProblem: a term with a value is set aside -- please report "
        "this as a bug");
  }
  if (!statement_error_.has_value()) {
    statement_error_ = *error;
  }
}

auto ConstraintProblem::Chosen(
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
  throw InternalError("ConstraintProblem: unknown declaration of a variable");
}

auto ConstraintProblem::IsMember(TermId of, const value::Enumeration& members)
    -> TermId {
  const std::uint32_t width = terms_.WidthOf(of);
  if (width <= kWordBits) {
    std::vector<ValueRange> numbers;
    for (std::size_t at = 0; at < members.Count(); ++at) {
      const value::ConstIntegralView member = members.MemberAt(at);
      if (!HoldsUnknown(member)) {
        AddNumber(numbers, member.value.front());
      }
    }
    return terms_.IsAmong(of, ValueSet(std::move(numbers)));
  }
  TermId any = terms_.Bool(false);
  for (const std::optional<TermValue>& member : TermValuesOf(members)) {
    if (member.has_value()) {
      any = terms_.Or(any, terms_.Equal(of, terms_.Constant(*member, width)));
    }
  }
  return any;
}

void ConstraintProblem::AddVariable(
    const ErasedReference& lent, const RandomPart& part, const void* value,
    const value::ValueType& type, bool random, ConstraintCycle* cycle,
    const value::Enumeration* members) {
  const std::uint32_t width = WidthOf(type);
  std::vector<ChosenPart> parts;
  std::optional<std::vector<std::optional<TermValue>>> named;
  TermId held;
  if (random) {
    const LeafId leaf =
        MakeLeaf(width, PartOfVariable{.variable = variables_.size()});
    parts.push_back({.leaf = leaf, .first = 0, .width = width});
    held = terms_.TermOf(leaf);
  } else {
    held = HeldNow(value, type);
  }
  // A chosen variable of an enumerated type takes one of the values the
  // enumeration names, whatever else its type could hold (LRM 18.5).
  if (random && members != nullptr) {
    hard_.push_back(
        Hard{
            .asks = {.condition = IsMember(held, *members)},
            .from_program = false});
    if (cycle != nullptr) {
      named = TermValuesOf(*members);
    }
  }
  variable_at_.emplace(lent.storage, variables_.size());
  variables_.push_back(
      Variable{
          .lent = lent,
          .type = &type,
          .term = Make(held),
          .parts = std::move(parts),
          .cycle = random ? cycle : nullptr,
          .members = std::move(named),
          .size_of = std::nullopt,
          .part = part});
}

void ConstraintProblem::ListPart(const RandomPart& part) {
  if (!listed_.has_value()) {
    throw InternalError(
        "ConstraintProblem: a part is listed for a call that lists none -- "
        "please report this as a bug");
  }
  listed_->push_back(part);
}

auto ConstraintProblem::ListsPart(
    const RandomizationModes* owner, const RandomVariablePath& path) const
    -> bool {
  return listed_.has_value() &&
         std::ranges::any_of(*listed_, [&](const RandomPart& listed) {
           return listed.owner == owner && listed.path == path;
         });
}

namespace {

// Calls `visit` on each number a distribution weighs by, in the order of its
// items: the bounds of each, where it has some, and its weight.
template <class Weighing, class Visit>
void VisitNumbers(Weighing& weighing, const Visit& visit) {
  for (auto& item : weighing.items) {
    if (item.range.has_value()) {
      visit(item.range->low);
      visit(item.range->high);
    }
    visit(item.weight);
  }
}

// Calls `visit` on every term a distribution states.
template <class Weighing, class Visit>
void VisitTermsOfWeighing(Weighing& weighing, const Visit& visit) {
  visit(weighing.subject);
  visit(weighing.guard);
  for (auto& item : weighing.items) {
    visit(item.member);
  }
  VisitNumbers(weighing, visit);
}

// Calls `visit` on every term a constraint states: its condition, and those of
// its distribution, where it is one.
template <class Constraint, class Visit>
void VisitTermsOfConstraint(Constraint& constraint, const Visit& visit) {
  visit(constraint.condition);
  if (constraint.weighing.has_value()) {
    VisitTermsOfWeighing(*constraint.weighing, visit);
  }
}

}  // namespace

void ConstraintProblem::Substitute(const LeafTerms& by) {
  std::vector<TermId*> terms;
  for (StatedTerm& stated : stated_) {
    if (auto* value = std::get_if<TermId>(&stated)) {
      terms.push_back(value);
    }
  }
  const auto add = [&](TermId& term) { terms.push_back(&term); };
  for (Hard& hard : hard_) {
    VisitTermsOfConstraint(hard.asks, add);
  }
  for (Soft& soft : soft_) {
    VisitTermsOfConstraint(soft.asks, add);
    add(soft.dropped);
  }
  terms_.Substitute(terms, by);
}

void ConstraintProblem::HoldWhatIsNotChosen() {
  LeafTerms by;
  for (const auto& [v, named] : named_bits_) {
    Variable& variable = variables_[v];
    if (variable.parts.empty()) {
      continue;
    }
    const auto width = static_cast<std::uint32_t>(named.size());
    const TermId now = HeldNow(variable.lent.storage, *variable.type);
    std::vector<ChosenPart> parts;
    std::vector<TermId> joined;
    std::uint32_t end = 0;
    for (std::uint32_t first = 0; first < width; first = end) {
      end = first + 1;
      while (end < width && named[end] == named[first]) {
        ++end;
      }
      if (named[first]) {
        const LeafId leaf =
            MakeLeaf(end - first, PartOfVariable{.variable = v});
        parts.push_back({.leaf = leaf, .first = first, .width = end - first});
        joined.push_back(terms_.TermOf(leaf));
      } else {
        joined.push_back(terms_.Slice(now, first, end - first));
      }
    }
    by.emplace(variable.parts.front().leaf, terms_.Join(joined));
    variable.parts = std::move(parts);
  }
  named_bits_.clear();
  if (!by.empty()) {
    Substitute(by);
  }
}

void ConstraintProblem::PartAtOrderings() {
  std::map<std::size_t, std::set<std::uint32_t>> ends;
  for (const auto& [before, after] : order_) {
    for (const ConstraintPrimary* primary : {&before, &after}) {
      const auto* bits = std::get_if<BitsOfStorage>(primary);
      if (bits == nullptr) {
        continue;
      }
      if (const auto it = variable_at_.find(bits->storage);
          it != variable_at_.end()) {
        std::set<std::uint32_t>& of = ends[it->second];
        of.insert(static_cast<std::uint32_t>(bits->bits.lsb));
        of.insert(
            static_cast<std::uint32_t>(bits->bits.lsb + bits->bits.width));
      }
    }
  }
  LeafTerms by;
  for (const auto& [v, at] : ends) {
    std::vector<ChosenPart> parts;
    for (const ChosenPart& part : variables_[v].parts) {
      const std::uint32_t end = part.first + part.width;
      std::uint32_t first = part.first;
      std::vector<TermId> joined;
      for (auto it = at.upper_bound(first); it != at.end() && *it < end; ++it) {
        const LeafId leaf =
            MakeLeaf(*it - first, PartOfVariable{.variable = v});
        parts.push_back({.leaf = leaf, .first = first, .width = *it - first});
        joined.push_back(terms_.TermOf(leaf));
        first = *it;
      }
      if (joined.empty()) {
        parts.push_back(part);
        continue;
      }
      const LeafId leaf = MakeLeaf(end - first, PartOfVariable{.variable = v});
      parts.push_back({.leaf = leaf, .first = first, .width = end - first});
      joined.push_back(terms_.TermOf(leaf));
      by.emplace(part.leaf, terms_.Join(joined));
    }
    variables_[v].parts = std::move(parts);
  }
  if (!by.empty()) {
    Substitute(by);
  }
}

void ConstraintProblem::Members(
    const ErasedReference& lent, const value::Enumeration& members) {
  members_.insert_or_assign(lent.storage, members);
}

auto ConstraintProblem::MembersOf(const ErasedReference& lent) const
    -> const value::Enumeration* {
  const auto it = members_.find(lent.storage);
  return it == members_.end() ? nullptr : &it->second;
}

void ConstraintProblem::Declare(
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
  if (const auto it = variable_at_.find(lent.storage);
      it != variable_at_.end()) {
    choose(it->second);
    return;
  }
  const std::size_t index = variables_.size();
  // A variable a step holds is held from then on.
  AddVariable(
      lent, part, value, type, chosen && !held_.contains(part), cycle, members);
  if (chosen_bits.has_value()) {
    named_bits_.emplace(index, std::vector<bool>(WidthOf(type), false));
  }
  choose(index);
  if (within.has_value()) {
    arrays_.at(static_cast<std::size_t>(*within)).elements.push_back(index);
  }
}

auto ConstraintProblem::DeclareArray(
    const ErasedReference& whole, const RandomPart& part, ArrayResizer resize,
    bool chosen, std::optional<std::int64_t> within) -> std::int64_t {
  if (const auto it = array_at_.find(whole.storage); it != array_at_.end()) {
    return static_cast<std::int64_t>(it->second);
  }
  // A size a step holds is held from then on.
  const bool open = chosen && !held_.contains(part);
  if (open) {
    length_before_.try_emplace(part, resize.count());
  }
  array_at_.emplace(whole.storage, arrays_.size());
  arrays_.push_back(
      RandomArray{
          .whole = whole,
          .part = part,
          .resize = std::move(resize),
          .enabled = open,
          .within = within.transform(
              [](std::int64_t at) { return static_cast<std::size_t>(at); }),
          .elements = {},
          .size = std::nullopt});
  return static_cast<std::int64_t>(arrays_.size() - 1);
}

namespace {

// A size is an `int` (LRM 7.5.2), never negative.
constexpr std::uint32_t kSizeWidth = 32;
constexpr std::int64_t kSizeEnd = std::int64_t{1} << (kSizeWidth - 1);

}  // namespace

auto ConstraintProblem::ArraySize(
    const ErasedReference& whole, std::size_t count) -> std::int64_t {
  const auto it = array_at_.find(whole.storage);
  if (it == array_at_.end() || !arrays_[it->second].enabled) {
    return Make(terms_.Number(count, kSizeWidth));
  }
  const RandomArray& array = arrays_[it->second];
  if (!array.size.has_value()) {
    MakeSizeVariable(whole, it->second);
  }
  return variables_[*array.size].term;
}

void ConstraintProblem::MakeSizeVariable(
    const ErasedReference& whole, std::size_t a) {
  RandomArray& array = arrays_[a];
  // What read the array before its size was found open read it as it is now,
  // so the description is stated again with the size open from its start.
  opened_.insert(array.part);
  restate_ = restate_ || array.read_closed;
  const LeafId leaf =
      MakeLeaf(kSizeWidth, PartOfVariable{.variable = variables_.size()});
  const TermId size = terms_.TermOf(leaf);
  // What every size meets: it is never negative (LRM 7.5.2), and a bounded
  // queue holds no more elements than its declaration allows (LRM 7.10.5).
  const TermId largest = terms_.Number(
      static_cast<std::uint64_t>(std::min(array.resize.max_size, kSizeEnd - 1)),
      kSizeWidth);
  hard_.push_back(
      Hard{
          .asks = {.condition = terms_.Not(Below(largest, size, false))},
          .from_program = false});
  const std::int64_t term = Make(size);
  array.size = variables_.size();
  variables_.push_back(
      Variable{
          .lent = whole,
          .type = nullptr,
          .term = term,
          .parts = {{.leaf = leaf, .first = 0, .width = kSizeWidth}},
          .cycle = nullptr,
          .members = std::nullopt,
          .size_of = a,
          .part = array.part});
}

auto ConstraintProblem::SizeOf(const RandomArray& array) -> TermId {
  return Value(variables_.at(array.size.value()).term);
}

auto ConstraintProblem::SizeOpen(const ErasedReference& array) -> bool {
  const auto it = array_at_.find(array.storage);
  if (it == array_at_.end() || !arrays_[it->second].enabled) {
    return false;
  }
  RandomArray& open = arrays_[it->second];
  if (open.size.has_value()) {
    return true;
  }
  if (opened_.contains(open.part)) {
    MakeSizeVariable(array, it->second);
    return true;
  }
  open.read_closed = true;
  return false;
}

// A size is never negative and below 2^31 (LRM 7.5.2), so a position outside
// that is held by no size.
auto ConstraintProblem::Holds(
    const ErasedReference& array, std::int64_t position) -> std::int64_t {
  if (!SizeOpen(array)) {
    return Make(terms_.Bool(true));
  }
  if (position < 0 || position >= kSizeEnd) {
    return Make(terms_.Bool(false));
  }
  return Make(terms_.HoldsPosition(
      SizeOf(arrays_[array_at_.at(array.storage)]),
      static_cast<std::uint32_t>(position)));
}

auto ConstraintProblem::PastStorage(const ErasedReference& array)
    -> std::int64_t {
  if (!SizeOpen(array)) {
    return Make(terms_.Bool(false));
  }
  RandomArray& open = arrays_.at(array_at_.at(array.storage));
  open.read_past_storage = true;
  return Holds(array, static_cast<std::int64_t>(open.resize.count()));
}

auto ConstraintProblem::Unknown(std::int64_t like) -> std::int64_t {
  if (const auto error = Unevaluated({like})) {
    return *error;
  }
  return Make(terms_.TermOf(
      MakeLeaf(terms_.WidthOf(Value(like)), UnconstrainedValue{})));
}

void ConstraintProblem::Iterate(const ErasedReference& array) {
  arrays_.at(array_at_.at(array.storage)).awaited = true;
}

void ConstraintProblem::DeclareElementsOf(
    const ErasedReference& array, bool chosen) {
  if (chosen) {
    chosen_elements_.insert(array.storage);
  }
}

void ConstraintProblem::EnterIteration(const ErasedReference& array) {
  iterating_.push_back(array.storage);
}

void ConstraintProblem::LeaveIteration() {
  iterating_.pop_back();
}

void ConstraintProblem::EnterAssumption(std::int64_t term, std::int64_t value) {
  assumed_.push_back(Assumption{.term = term, .value = value});
}

void ConstraintProblem::LeaveAssumption() {
  assumed_.pop_back();
}

auto ConstraintProblem::AsAssumed(std::int64_t term) -> std::int64_t {
  const auto it = std::ranges::find_if(assumed_, [&](const Assumption& known) {
    return Value(known.term) == Value(term);
  });
  return it == assumed_.end() ? term : it->value;
}

auto ConstraintProblem::PastEndFails(const ErasedReference& array) -> bool {
  if (!chosen_elements_.contains(array.storage)) {
    return false;
  }
  if (std::ranges::find(iterating_, array.storage) != iterating_.end()) {
    return true;
  }
  const auto it = array_at_.find(array.storage);
  if (it == array_at_.end()) {
    return true;
  }
  const RandomArray& sized = arrays_[it->second];
  return !sized.size.has_value() && !held_.contains(sized.part);
}

void ConstraintProblem::Restart() {
  terms_ = ConstraintTerms{};
  meanings_.clear();
  stated_.clear();
  variables_.clear();
  variable_at_.clear();
  named_bits_.clear();
  members_.clear();
  hard_.clear();
  soft_.clear();
  primaries_.clear();
  order_.clear();
  unplaced_.reset();
  distributions_.clear();
  unique_.clear();
  memberships_.clear();
  arrays_.clear();
  array_at_.clear();
  chosen_elements_.clear();
  iterating_.clear();
  assumed_.clear();
  computations_.clear();
  placing_.clear();
  statement_error_.reset();
  restate_ = false;
  answer_.clear();
  cycled_.clear();
  reaches_.clear();
  if (listed_.has_value()) {
    listed_->clear();
  }
}

auto ConstraintProblem::Computation() -> std::int64_t {
  computations_.emplace_back();
  return static_cast<std::int64_t>(computations_.size() - 1);
}

void ConstraintProblem::ComputationReads(
    std::int64_t computation, std::int64_t term) {
  std::unordered_set<std::size_t>& reads =
      computations_.at(static_cast<std::size_t>(computation));
  reads.merge(RandomVariablesRead(term));
  reads.merge(AwaitedBy(term));
}

auto ConstraintProblem::ComputationReady(std::int64_t computation) const
    -> bool {
  return computations_.at(static_cast<std::size_t>(computation)).empty();
}

auto ConstraintProblem::ComputationUnknown(
    std::int64_t computation, std::int64_t width) -> std::int64_t {
  return Make(terms_.TermOf(MakeLeaf(
      static_cast<std::uint32_t>(width),
      AwaitedValue{
          .awaits = computations_.at(static_cast<std::size_t>(computation)),
          .unnamed = false})));
}

auto ConstraintProblem::Known(std::int64_t term) -> bool {
  return IsEvaluated(term) && AwaitedBy(term).empty();
}

auto ConstraintProblem::UnnamedPart(std::int64_t why, std::int64_t width)
    -> std::int64_t {
  if (!IsEvaluated(why)) {
    return why;
  }
  std::unordered_set<std::size_t> awaits = AwaitedBy(why);
  if (awaits.empty()) {
    throw InternalError(
        "ConstraintProblem: a name waits for a value that is known -- please "
        "report this as a bug");
  }
  return Make(terms_.TermOf(MakeLeaf(
      static_cast<std::uint32_t>(width),
      AwaitedValue{.awaits = std::move(awaits), .unnamed = true})));
}

auto ConstraintProblem::RandomVariablesRead(std::int64_t term)
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> read;
  if (const auto* value = std::get_if<TermId>(&Stated(term))) {
    for (const LeafId leaf : terms_.LeavesRead(std::span(value, 1))) {
      if (const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at])) {
        read.insert(part->variable);
      }
    }
  }
  return read;
}

auto ConstraintProblem::AwaitedBy(std::int64_t term)
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  if (const auto* value = std::get_if<TermId>(&Stated(term))) {
    for (const LeafId leaf : terms_.LeavesRead(std::span(value, 1))) {
      if (const AwaitedValue* unknown = AwaitedAt(leaf)) {
        awaited.insert(unknown->awaits.begin(), unknown->awaits.end());
      }
    }
  }
  return awaited;
}

namespace {

// The items of `items` that `taken` marks, in order. Each is moved into a new
// list, since moving one onto itself would leave it empty.
template <class T>
void Keep(std::vector<T>& items, const std::vector<bool>& taken) {
  std::vector<T> kept;
  for (std::size_t i = 0; i < items.size(); ++i) {
    if (taken[i]) {
      kept.push_back(std::move(items[i]));
    }
  }
  items = std::move(kept);
}

// Every value of `to` is at least `by` above the highest value of `from`.
struct Raise {
  std::span<const LeafId> from;
  std::span<const LeafId> to;
  std::size_t by;
};

// Raises the values `at` until every one of `raises` holds, which leaves each
// at the longest path that leads to it; false where they cannot all hold. A
// path takes each raise at most once, so a value still growing once every one
// has had a round is on a circle of them.
auto RaiseAlong(std::span<const Raise> raises, std::vector<std::size_t>& at)
    -> bool {
  for (std::size_t round = 0;; ++round) {
    bool grew = false;
    for (const Raise& raise : raises) {
      std::optional<std::size_t> least;
      for (const LeafId leaf : raise.from) {
        least = std::max(least.value_or(0), at[leaf.at] + raise.by);
      }
      for (const LeafId leaf : raise.to) {
        if (least.has_value() && at[leaf.at] < *least) {
          at[leaf.at] = *least;
          grew = true;
        }
      }
    }
    if (!grew) {
      return true;
    }
    if (round == raises.size()) {
      return false;
    }
  }
}

void JoinAll(EquivalenceClasses& classes, std::span<const LeafId> leaves) {
  for (const LeafId leaf : leaves) {
    classes.Join(leaves.front().at, leaf.at);
  }
}

auto MessageOf(EvaluationErrorKind kind) -> base::DiagMessage {
  switch (kind) {
    case EvaluationErrorKind::kNullObject:
      return base::DiagMessage(
          "a constraint reaches through a null object handle");
    case EvaluationErrorKind::kNoElement:
      return base::DiagMessage(
          "a constraint reads an element its random array does not hold");
    case EvaluationErrorKind::kWrongTag:
      return base::DiagMessage(
          "a constraint reads a member of a tagged union its tag does not "
          "name");
  }
  throw InternalError(
      "ConstraintProblem: unknown evaluation error -- please report this as a "
      "bug");
}

}  // namespace

void ConstraintProblem::Fail(const EvaluationError& error) {
  if (failed_) {
    return;
  }
  failed_ = true;
  runtime_->Diagnostic().ReportAt(
      error.at, Severity::kError, MessageOf(error.kind));
}

auto ConstraintProblem::LeavesOf(const Variable& variable)
    -> std::vector<LeafId> {
  std::vector<LeafId> leaves;
  leaves.reserve(variable.parts.size());
  for (const ChosenPart& part : variable.parts) {
    leaves.push_back(part.leaf);
  }
  return leaves;
}

auto ConstraintProblem::BitsLeftOpen() const -> std::uint64_t {
  std::uint64_t open = 0;
  for (const Variable& variable : variables_) {
    for (const ChosenPart& part : variable.parts) {
      open += part.width;
    }
  }
  return open;
}

auto ConstraintProblem::NextStep() -> bool {
  if constexpr (kKeepsStatistics) {
    under_way_->Stated(BitsLeftOpen());
  }
  const std::optional<EvaluationError> error =
      std::exchange(statement_error_, std::nullopt);
  const auto taken = [&](bool took) {
    if (took) {
      Restart();
    }
    return took;
  };
  if (failed_) {
    return false;
  }
  if (restate_) {
    return taken(true);
  }
  PinSizesTheAnswerDrops();
  // A handle array whose objects wait to join has its size held: chosen with
  // the awaited sizes where a constraint reads it, and kept otherwise, once
  // no part of the description still to be stated could read it.
  for (RandomArray& array : arrays_) {
    if (array.joins_later && array.size.has_value()) {
      array.awaited = true;
    }
  }
  if (AwaitedByTheUnstated().empty()) {
    bool joins = false;
    for (const RandomArray& array : arrays_) {
      if (array.joins_later) {
        held_.insert(array.part);
        joins = true;
      }
    }
    if (joins) {
      return taken(true);
    }
  }
  if (Grow()) {
    return taken(true);
  }
  if (!Awaited().empty()) {
    RestartChangedCycles();
    if (!ChooseAwaited() && !ReopenDrawnAhead()) {
      failed_ = true;
      return false;
    }
    return taken(true);
  }
  if (error.has_value()) {
    if (ReopenDrawnAhead()) {
      return taken(true);
    }
    Fail(*error);
    return false;
  }
  RestartChangedCycles();
  if (!Solve()) {
    if (ReopenDrawnAhead()) {
      return taken(true);
    }
    failed_ = true;
    return false;
  }
  return taken(GrowToAnswer());
}

auto ConstraintProblem::Awaited() const -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  for (const std::unordered_set<std::size_t>& reads : computations_) {
    awaited.insert(reads.begin(), reads.end());
  }
  for (const RandomArray& array : arrays_) {
    if (array.awaited && array.size.has_value()) {
      awaited.insert(*array.size);
    }
  }
  return awaited;
}

auto ConstraintProblem::AwaitedByTheUnstated() const
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  for (const LeafMeaning& meaning : meanings_) {
    const auto* unknown = std::get_if<AwaitedValue>(&meaning);
    if (unknown != nullptr && unknown->unnamed) {
      awaited.insert(unknown->awaits.begin(), unknown->awaits.end());
    }
  }
  for (const RandomArray& array : arrays_) {
    if (array.awaited && array.size.has_value()) {
      awaited.insert(*array.size);
    }
  }
  // A name the call places has its part once a step holds what its position
  // reads, which it does only where something waits for that.
  for (const std::size_t v : Awaited()) {
    if (placing_.contains(v)) {
      awaited.insert(v);
    }
  }
  return awaited;
}

auto ConstraintProblem::NumbersOf(const Weighing& weighing)
    -> std::vector<TermId> {
  std::vector<TermId> numbers;
  VisitNumbers(weighing, [&](TermId number) { numbers.push_back(number); });
  return numbers;
}

auto ConstraintProblem::TermsOf(const Constraint& constraint)
    -> std::vector<TermId> {
  std::vector<TermId> terms;
  VisitTermsOfConstraint(
      constraint, [&](TermId term) { terms.push_back(term); });
  return terms;
}

auto ConstraintProblem::EveryLeafRead() -> LeavesOfConstraints {
  LeavesOfConstraints read;
  read.hard.reserve(hard_.size());
  for (const Hard& hard : hard_) {
    read.hard.push_back(terms_.LeavesRead(TermsOf(hard.asks)));
  }
  read.soft.reserve(soft_.size());
  for (const Soft& soft : soft_) {
    read.soft.push_back(terms_.LeavesRead(TermsOf(Asked(soft))));
  }
  return read;
}

auto ConstraintProblem::ChooseAwaited() -> bool {
  PartAtOrderings();
  const LeavesOfConstraints read = EveryLeafRead();
  const std::vector<Precedence> precedences = Precedences(read);
  const std::vector<std::size_t> depth = Depths(precedences);
  // A constraint reading a value not yet known, or a variable chosen a step
  // later, is split off from this step (LRM 18.5.11); every other one is
  // solved, so what is held here leaves the rest an answer wherever one is
  // left at all.
  const auto now = [&](const std::vector<std::vector<LeafId>>& constraints) {
    std::vector<bool> solved;
    solved.reserve(constraints.size());
    for (const std::vector<LeafId>& leaves : constraints) {
      solved.push_back(std::ranges::none_of(leaves, [&](LeafId leaf) {
        return AwaitedAt(leaf) != nullptr || depth[leaf.at] > 0;
      }));
    }
    return solved;
  };
  Keep(hard_, now(read.hard));
  Keep(soft_, now(read.soft));

  // An ordering or a disable naming a part at a position chosen here names
  // bits once the description is stated again.
  unplaced_.reset();
  if (!Solve()) {
    return false;
  }
  const std::vector<std::uint32_t> group = Groups(EveryLeafRead());
  const std::vector<std::size_t> height = Heights();
  const std::unordered_set<std::size_t> awaited = Awaited();
  // While a part of the description is not stated, which any variable may turn
  // out to stand in, only what it waits for is held, and what an order puts
  // before that.
  const std::unordered_set<std::size_t> unstated = AwaitedByTheUnstated();
  std::vector<bool> needed(meanings_.size(), false);
  const auto is_needed = [&](LeafId leaf) { return needed[leaf.at]; };
  for (const std::size_t v : unstated) {
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      needed[leaf.at] = true;
    }
  }
  for (bool grew = true; grew;) {
    grew = false;
    for (const Precedence& each : precedences) {
      if (std::ranges::any_of(each.after, is_needed) &&
          !std::ranges::all_of(each.first, is_needed)) {
        for (const LeafId leaf : each.first) {
          needed[leaf.at] = true;
        }
        grew = true;
      }
    }
  }
  const auto chosen_in_this_step = [&](std::size_t v) {
    return std::ranges::all_of(LeavesOf(variables_[v]), [&](LeafId leaf) {
      return depth[leaf.at] == 0;
    });
  };
  const auto needed_now = [&](std::size_t v) {
    return unstated.empty() ||
           std::ranges::any_of(LeavesOf(variables_[v]), is_needed);
  };
  // What the rest waits for is held where nothing it waits for comes first,
  // and with it whatever is chosen before it: a `randc` variable, which is
  // solved before the others even where a part not yet stated then fails the
  // call for it (LRM 18.4.2), and one in a set before the lowest it is chosen
  // in (LRM 18.5.9). What shares a set with it is chosen again once it is held,
  // since only it is a state variable to what waits (LRM 18.5.7.1, 18.5.11).
  std::unordered_map<std::uint32_t, std::size_t> lowest;
  std::vector<std::size_t> held;
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (!awaited.contains(v) || !chosen_in_this_step(v) || !needed_now(v)) {
      continue;
    }
    held.push_back(v);
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      const auto [at, fresh] =
          lowest.try_emplace(group[leaf.at], height[leaf.at]);
      if (!fresh) {
        at->second = std::min(at->second, height[leaf.at]);
      }
    }
  }
  if (held.empty()) {
    throw InternalError(
        "ConstraintProblem: nothing the description waits for can be chosen "
        "first -- please report this as a bug");
  }
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    const Variable& variable = variables_[v];
    if (awaited.contains(v) || !chosen_in_this_step(v)) {
      continue;
    }
    if (std::ranges::any_of(LeavesOf(variable), [&](LeafId leaf) {
          const auto at = lowest.find(group[leaf.at]);
          return at != lowest.end() &&
                 (variable.cycle != nullptr ||
                  (needed_now(v) && height[leaf.at] > at->second));
        })) {
      held.push_back(v);
      // A `randc` variable is state to every other, so its value stays.
      if (variable.cycle == nullptr) {
        drawn_ahead_.push_back(variable.part);
      }
    }
  }
  Hold(held);
  return true;
}

auto ConstraintProblem::ReopenDrawnAhead() -> bool {
  for (const RandomPart& part : drawn_ahead_) {
    held_.erase(part);
  }
  return !std::exchange(drawn_ahead_, {}).empty();
}

auto ConstraintProblem::GroupsTiedByHard(
    std::span<const std::vector<LeafId>> read) const
    -> std::vector<std::uint32_t> {
  EquivalenceClasses classes(static_cast<std::uint32_t>(meanings_.size()));
  for (const std::vector<LeafId>& leaves : read) {
    JoinAll(classes, leaves);
  }
  for (const Variable& variable : variables_) {
    JoinAll(classes, LeavesOf(variable));
  }
  return classes.Leaders();
}

auto ConstraintProblem::Grow() -> bool {
  if (std::ranges::none_of(arrays_, &RandomArray::read_past_storage)) {
    return false;
  }
  // A name whose part is not known yet may name any size.
  if (std::ranges::any_of(meanings_, [](const LeafMeaning& meaning) {
        const auto* unknown = std::get_if<AwaitedValue>(&meaning);
        return unknown != nullptr && unknown->unnamed;
      })) {
    return false;
  }
  std::vector<std::vector<LeafId>> read;
  read.reserve(hard_.size());
  for (const Hard& hard : hard_) {
    read.push_back(terms_.LeavesRead(TermsOf(hard.asks)));
  }
  const std::vector<std::uint32_t> group = GroupsTiedByHard(read);
  // A size a value not known yet bears on has no largest until that value is
  // known.
  std::unordered_set<std::uint32_t> awaited;
  for (std::size_t leaf = 0; leaf < meanings_.size(); ++leaf) {
    if (std::holds_alternative<AwaitedValue>(meanings_[leaf])) {
      awaited.insert(group[leaf]);
    }
  }
  // How large a size can be follows from the hard constraints it is tied to
  // alone, so the sizes of each group are asked about beside its constraints.
  struct SizesOfGroup {
    std::vector<TermId> conditions;
    std::vector<std::size_t> arrays;
    std::vector<TermId> sizes;
  };
  std::map<std::uint32_t, SizesOfGroup> asked;
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    const RandomArray& array = arrays_[a];
    if (!array.read_past_storage) {
      continue;
    }
    // A size already held has its array hold every element it counts.
    const Variable& size = variables_[*array.size];
    if (size.parts.empty() ||
        awaited.contains(group[size.parts.front().leaf.at])) {
      continue;
    }
    SizesOfGroup& of = asked[group[size.parts.front().leaf.at]];
    of.arrays.push_back(a);
    of.sizes.push_back(SizeOf(array));
  }
  for (std::size_t i = 0; i < hard_.size(); ++i) {
    if (read[i].empty()) {
      continue;
    }
    if (const auto it = asked.find(group[read[i].front().at]);
        it != asked.end()) {
      it->second.conditions.push_back(hard_[i].asks.condition);
    }
  }
  // The largest size the hard constraints allow is what an array is grown to:
  // the answer's size is at most that, and every position below it is then an
  // element the constraints read.
  std::vector<std::pair<std::size_t, std::uint64_t>> grown;
  for (const auto& [leader, of] : asked) {
    const std::optional<std::vector<std::uint64_t>> largest =
        LargestOfEach(terms_, of.conditions, of.sizes, work_);
    if (!largest.has_value()) {
      continue;
    }
    for (std::size_t i = 0; i < of.arrays.size(); ++i) {
      if ((*largest)[i] > arrays_[of.arrays[i]].resize.count()) {
        SnapshotOutermost(of.arrays[i]);
        grown.emplace_back(of.arrays[i], (*largest)[i]);
      }
    }
  }
  const bool grew = !grown.empty();
  ResizeArrays(std::move(grown));
  return grew;
}

auto ConstraintProblem::Outermost(std::size_t array) const -> std::size_t {
  while (arrays_[array].within.has_value()) {
    array = *arrays_[array].within;
  }
  return array;
}

auto ConstraintProblem::LiesWithin(std::size_t inner, std::size_t outer) const
    -> bool {
  for (std::optional<std::size_t> at = inner; at.has_value();
       at = arrays_[*at].within) {
    if (*at == outer) {
      return true;
    }
  }
  return false;
}

auto ConstraintProblem::LeavesHeldBy(std::size_t array) const
    -> std::vector<LeafId> {
  std::vector<LeafId> leaves;
  const auto take = [&](std::size_t v) {
    std::ranges::copy(LeavesOf(variables_[v]), std::back_inserter(leaves));
  };
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    if (!LiesWithin(a, array)) {
      continue;
    }
    if (a != array && arrays_[a].size.has_value()) {
      take(*arrays_[a].size);
    }
    for (const std::size_t v : arrays_[a].elements) {
      take(v);
    }
  }
  return leaves;
}

void ConstraintProblem::PinSizesTheAnswerDrops() {
  for (const RandomArray& array : arrays_) {
    if (!array.size.has_value()) {
      continue;
    }
    std::optional<TermId> held;
    for (std::optional<std::size_t> around = array.within; around.has_value();
         around = arrays_[*around].within) {
      const RandomArray& outer = arrays_[*around];
      if (!outer.size.has_value()) {
        continue;
      }
      // The step below the outer array's own is the position it holds this
      // array at, since an array whose size the program chooses holds its
      // elements by position.
      const std::size_t position = std::visit(
          Overloaded{
              [](const RandomVariablePath::Element& element) {
                return element.position;
              },
              [](const RandomVariablePath::Member&) -> std::size_t {
                throw InternalError(
                    "ConstraintProblem: an array whose size is chosen holds a "
                    "member -- please report this as a bug");
              },
              [](const RandomVariablePath::Entry&) -> std::size_t {
                throw InternalError(
                    "ConstraintProblem: an array whose size is chosen holds an "
                    "entry -- please report this as a bug");
              }},
          array.part.path.steps.at(outer.part.path.steps.size()));
      const TermId holds =
          Truth(Holds(outer.whole, static_cast<std::int64_t>(position)));
      held = held.has_value() ? terms_.And(*held, holds) : holds;
    }
    if (!held.has_value()) {
      continue;
    }
    const TermId kept = terms_.Equal(
        SizeOf(array), terms_.Number(array.resize.count(), kSizeWidth));
    hard_.push_back(
        Hard{
            .asks = {.condition = terms_.Or(*held, kept)},
            .from_program = false});
  }
}

void ConstraintProblem::SnapshotOutermost(std::size_t array) {
  const RandomArray& outermost = arrays_[Outermost(array)];
  if (snapshotted_.insert(outermost.whole.storage).second) {
    undo_.push_back(outermost.resize.snapshot());
  }
}

void ConstraintProblem::ResizeArrays(
    std::vector<std::pair<std::size_t, std::uint64_t>> counts) {
  const base::SourceLocationScope bound(written_at_);
  // An array is declared before the arrays within it, so the last declared
  // is resized first.
  std::ranges::sort(counts, std::ranges::greater{}, [](const auto& resized) {
    return resized.first;
  });
  for (const auto& [array, count] : counts) {
    if (count > work_.NodeBudget()) {
      throw SimulationError::LimitOfTheTool(
          "the constraints allow a random array {} elements long, past what "
          "the run can count",
          count);
    }
    arrays_[array].resize.resize(static_cast<std::size_t>(count));
  }
}

auto ConstraintProblem::GrowToAnswer() -> bool {
  const bool passes =
      std::ranges::any_of(arrays_, [&](const RandomArray& array) {
        return array.size.has_value() &&
               DrawnCount(variables_[*array.size]) > array.resize.count();
      });
  if (!passes) {
    return false;
  }
  std::vector<std::size_t> held;
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (!variables_[v].parts.empty()) {
      held.push_back(v);
    }
  }
  Hold(held);
  return true;
}

auto ConstraintProblem::ValueWith(TermId term, const LeafTerms& chosen)
    -> TermValue {
  const std::array restated{&term};
  terms_.Substitute(restated, chosen);
  const auto words = terms_.ConstantOf(term);
  if (!words.has_value()) {
    throw InternalError(
        "ConstraintProblem: a value is read before all of it is chosen -- "
        "please report this as a bug");
  }
  return {words->begin(), words->end()};
}

auto ConstraintProblem::DrawnValue(const Variable& variable) -> TermValue {
  return ValueWith(Value(variable.term), answer_);
}

auto ConstraintProblem::DrawnCount(const Variable& variable) -> std::size_t {
  return DrawnValue(variable).front();
}

void ConstraintProblem::WriteDrawn(const Variable& variable) {
  const TermValue drawn = DrawnValue(variable);
  Planes planes = ReadPlanes(variable.lent.storage, *variable.type);
  for (const ChosenPart& part : variable.parts) {
    const std::uint32_t end = part.first + part.width;
    for (std::uint32_t at = part.first; at < end;) {
      const std::uint32_t word = at / kWordBits;
      const std::uint32_t next = std::min(end, (word + 1) * kWordBits);
      const std::uint64_t written = value::LowBits(next - at)
                                    << (at % kWordBits);
      planes.value[word] =
          (planes.value[word] & ~written) | (drawn[word] & written);
      planes.unknown[word] &= ~written;
      at = next;
    }
  }
  WritePlanes(variable.lent, *variable.type, planes);
}

void ConstraintProblem::Hold(std::span<const std::size_t> held) {
  std::unordered_map<std::size_t, std::size_t> element_of;
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    for (const std::size_t v : arrays_[a].elements) {
      element_of.emplace(v, a);
    }
  }
  for (const std::size_t v : held) {
    const Variable& variable = variables_[v];
    if (variable.size_of.has_value()) {
      continue;
    }
    if (const auto it = element_of.find(v); it != element_of.end()) {
      SnapshotOutermost(it->second);
    } else {
      undo_.emplace_back(
          [lent = variable.lent, type = variable.type,
           before = ReadPlanes(variable.lent.storage, *variable.type)] {
            WritePlanes(lent, *type, before);
          });
    }
    WriteDrawn(variable);
    held_.insert(variable.part);
    for (const auto& [cycle, value] : cycled_) {
      if (cycle == variable.cycle) {
        held_cycles_.emplace_back(cycle, value);
      }
    }
  }
  std::vector<std::pair<std::size_t, std::uint64_t>> sizes;
  for (const std::size_t v : held) {
    const Variable& variable = variables_[v];
    if (!variable.size_of.has_value()) {
      continue;
    }
    SnapshotOutermost(*variable.size_of);
    sizes.emplace_back(*variable.size_of, DrawnCount(variable));
    held_.insert(variable.part);
  }
  ResizeArrays(std::move(sizes));
}

void ConstraintProblem::Abandon() {
  under_way_->Failed();
  for (const std::function<void()>& undo : std::views::reverse(undo_)) {
    undo();
  }
  undo_.clear();
  snapshotted_.clear();
  // A cycle has given the value it held, though the call failed on it, or every
  // later call would be given it again and fail again (LRM 18.4.2).
  for (const auto& [cycle, value] : held_cycles_) {
    cycle->Take(value, CallGenerator());
  }
}

auto ConstraintProblem::Named(
    const ErasedReference& lent, const void* value,
    const value::ValueType& type) -> std::int64_t {
  if (const auto it = variable_at_.find(lent.storage);
      it != variable_at_.end()) {
    return variables_[it->second].term;
  }
  // Every variable the call may choose is declared before a constraint names
  // one, so this is a state variable (LRM 18.3).
  return Constant(value, type);
}

auto ConstraintProblem::Constant(
    const void* value, const value::ValueType& type) -> std::int64_t {
  const value::LoadedWords loaded = IntegralTypeOf(type).Load(value);
  const value::ConstIntegralView view = loaded.View();
  if (view.value.size() != 1) {
    return Make(HeldAt(view));
  }
  const std::uint64_t unknown = view.unknown.empty() ? 0 : view.unknown.front();
  return Make(
      HeldNumber{
          .number = view.value.front() & ~unknown,
          .width = static_cast<std::uint32_t>(view.width)});
}

auto ConstraintProblem::HeldNow(const void* value, const value::ValueType& type)
    -> TermId {
  const value::LoadedWords loaded = IntegralTypeOf(type).Load(value);
  return HeldAt(loaded.View());
}

auto ConstraintProblem::HeldAt(const value::ConstIntegralView& view) -> TermId {
  const auto width = static_cast<std::uint32_t>(view.width);
  if (!HoldsUnknown(view)) {
    return terms_.Constant(view.value, width);
  }
  TermValue held(view.value.begin(), view.value.end());
  for (std::size_t i = 0; i < held.size(); ++i) {
    held[i] &= ~view.unknown[i];
  }
  return terms_.Constant(held, width);
}

auto ConstraintProblem::NoObject(base::SourceLocation at) -> std::int64_t {
  return Make(
      EvaluationError{.kind = EvaluationErrorKind::kNullObject, .at = at});
}

auto ConstraintProblem::NoElement(base::SourceLocation at) -> std::int64_t {
  return Make(
      EvaluationError{.kind = EvaluationErrorKind::kNoElement, .at = at});
}

auto ConstraintProblem::WrongTag(base::SourceLocation at) -> std::int64_t {
  return Make(
      EvaluationError{.kind = EvaluationErrorKind::kWrongTag, .at = at});
}

auto ConstraintProblem::Negate(std::int64_t a) -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  return Make(terms_.Negate(Value(a)));
}

auto ConstraintProblem::BitwiseNot(std::int64_t a) -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  return Make(terms_.Not(Value(a)));
}

auto ConstraintProblem::ReduceAnd(std::int64_t a) -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  return Make(terms_.Not(terms_.AnyBit(terms_.Not(Value(a)))));
}

auto ConstraintProblem::ReduceOr(std::int64_t a) -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  return Make(Truth(a));
}

// The parity of a value is that of its two halves xored.
auto ConstraintProblem::ReduceXor(std::int64_t a) -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  TermId left = Value(a);
  while (terms_.WidthOf(left) > 1) {
    const std::uint32_t width = terms_.WidthOf(left);
    const std::uint32_t half = (width + 1) / 2;
    left = terms_.Binary(
        BinaryOperator::kXor, terms_.Slice(left, 0, half),
        terms_.ZeroExtend(terms_.Slice(left, half, width - half), half));
  }
  return Make(left);
}

auto ConstraintProblem::LogicalNot(std::int64_t a) -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  return Make(terms_.Not(Truth(a)));
}

auto ConstraintProblem::Operation(
    BinaryOperator op, std::int64_t a, std::int64_t b) -> std::int64_t {
  if (const auto error = Unevaluated({a, b})) {
    return *error;
  }
  return Make(terms_.Binary(op, Value(a), Value(b)));
}

auto ConstraintProblem::Below(TermId a, TermId b, bool is_signed) -> TermId {
  return terms_.Binary(
      is_signed ? BinaryOperator::kLessSigned : BinaryOperator::kLess, a, b);
}

auto ConstraintProblem::Add(std::int64_t a, std::int64_t b) -> std::int64_t {
  return Operation(BinaryOperator::kAdd, a, b);
}

auto ConstraintProblem::Subtract(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return Operation(BinaryOperator::kSubtract, a, b);
}

auto ConstraintProblem::Multiply(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return Operation(BinaryOperator::kMultiply, a, b);
}

auto ConstraintProblem::Divide(std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return Operation(
      is_signed ? BinaryOperator::kDivideSigned : BinaryOperator::kDivide, a,
      b);
}

auto ConstraintProblem::Remainder(
    std::int64_t a, std::int64_t b, bool is_signed) -> std::int64_t {
  return Operation(
      is_signed ? BinaryOperator::kRemainderSigned : BinaryOperator::kRemainder,
      a, b);
}

auto ConstraintProblem::BitwiseAnd(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return Operation(BinaryOperator::kAnd, a, b);
}

auto ConstraintProblem::BitwiseOr(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return Operation(BinaryOperator::kOr, a, b);
}

auto ConstraintProblem::BitwiseXor(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  return Operation(BinaryOperator::kXor, a, b);
}

auto ConstraintProblem::ShiftLeft(std::int64_t a, std::int64_t amount)
    -> std::int64_t {
  return Operation(BinaryOperator::kShiftLeft, a, amount);
}

auto ConstraintProblem::ShiftRight(
    std::int64_t a, std::int64_t amount, bool arithmetic) -> std::int64_t {
  return Operation(
      arithmetic ? BinaryOperator::kShiftRightSigned
                 : BinaryOperator::kShiftRight,
      a, amount);
}

auto ConstraintProblem::Equal(std::int64_t a, std::int64_t b) -> std::int64_t {
  if (const auto error = Unevaluated({a, b})) {
    return *error;
  }
  return Operation(BinaryOperator::kEqual, AsAssumed(a), AsAssumed(b));
}

auto ConstraintProblem::Less(std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  return Operation(
      is_signed ? BinaryOperator::kLessSigned : BinaryOperator::kLess, a, b);
}

// An operand that is false decides `&&`, and one that is true decides `||`,
// whatever the other would give, an evaluation error included; otherwise an
// operand with no value is what the operation gives (LRM 18.5.12, Figure
// 18-3).
auto ConstraintProblem::LogicalAnd(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (HeldAs(a, false) || HeldAs(b, false)) {
    return Make(terms_.Bool(false));
  }
  if (const auto error = UnevaluatedUnlessDecided({a, b})) {
    return *error;
  }
  return Make(terms_.And(Truth(a), Truth(b)));
}

auto ConstraintProblem::LogicalOr(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (HeldAs(a, true) || HeldAs(b, true)) {
    return Make(terms_.Bool(true));
  }
  if (const auto error = UnevaluatedUnlessDecided({a, b})) {
    return *error;
  }
  return Make(terms_.Or(Truth(a), Truth(b)));
}

auto ConstraintProblem::Concatenate(std::int64_t high, std::int64_t low)
    -> std::int64_t {
  return Operation(BinaryOperator::kConcatenate, high, low);
}

// A condition that is held decides which operand the select gives, as a
// guard's does (LRM 11.4.11, 18.5.12).
auto ConstraintProblem::Select(
    std::int64_t condition, std::int64_t then_term, std::int64_t else_term)
    -> std::int64_t {
  if (const auto error = Unevaluated({condition})) {
    return *error;
  }
  if (HeldAs(condition, true)) {
    return then_term;
  }
  if (HeldAs(condition, false)) {
    return else_term;
  }
  if (const auto error =
          UnevaluatedUnlessDecided({condition, then_term, else_term})) {
    return *error;
  }
  return Make(
      terms_.Select(Truth(condition), Value(then_term), Value(else_term)));
}

auto ConstraintProblem::Membership(std::int64_t of) -> std::int64_t {
  const auto error = Unevaluated({of});
  memberships_.push_back(
      MembershipTerm{
          .of = error.has_value() ? of : AsAssumed(of),
          .numbers = {},
          .is_other = terms_.Bool(false),
          .error = error});
  return static_cast<std::int64_t>(memberships_.size() - 1);
}

void ConstraintProblem::MembershipValue(
    std::int64_t membership, std::int64_t value, std::int64_t present) {
  MembershipTerm& asked = memberships_.at(static_cast<std::size_t>(membership));
  if (asked.error.has_value()) {
    return;
  }
  asked.error = Unevaluated({value, present});
  if (asked.error.has_value()) {
    return;
  }
  const std::int64_t one = AsAssumed(value);
  if (const std::optional<std::uint64_t> number = NumberOf(one);
      number.has_value() && HeldAs(present, true)) {
    AddNumber(asked.numbers, *number);
    return;
  }
  asked.is_other = terms_.Or(
      asked.is_other,
      terms_.And(Truth(present), terms_.Equal(Value(asked.of), Value(one))));
}

auto ConstraintProblem::MembershipHolds(std::int64_t membership)
    -> std::int64_t {
  MembershipTerm& asked = memberships_.at(static_cast<std::size_t>(membership));
  if (asked.error.has_value()) {
    return *asked.error;
  }
  const TermId of = Value(asked.of);
  if (terms_.WidthOf(of) > kWordBits) {
    return Make(asked.is_other);
  }
  return Make(terms_.Or(
      asked.is_other, terms_.IsAmong(of, ValueSet(std::move(asked.numbers)))));
}

auto ConstraintProblem::Resize(
    std::int64_t a, std::int64_t width, bool sign_extend) -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  const TermId of = Value(a);
  const auto to = static_cast<std::uint32_t>(width);
  if (to <= terms_.WidthOf(of)) {
    return Make(terms_.Slice(of, 0, to));
  }
  return Make(
      sign_extend ? terms_.SignExtend(of, to) : terms_.ZeroExtend(of, to));
}

auto ConstraintProblem::Slice(
    std::int64_t a, std::int64_t position, std::int64_t width) -> std::int64_t {
  if (const auto error = Unevaluated({a, position})) {
    return *error;
  }
  const TermId of = Value(a);
  const TermId from = Value(position);
  const auto bits = static_cast<std::uint32_t>(width);
  if (!terms_.ConstantOf(from).has_value()) {
    // As many zeros below the value as a slice may start under it, less the
    // one bit it must reach, so every such position counts from zero up.
    const std::uint32_t below = bits - 1;
    const TermId padded =
        below == 0 ? of : terms_.Concatenate(of, terms_.Number(0, below));
    const TermId moved = terms_.Binary(
        BinaryOperator::kAdd, from, terms_.Number(below, terms_.WidthOf(from)));
    return Make(terms_.Slice(
        terms_.Binary(BinaryOperator::kShiftRight, padded, moved), 0, bits));
  }
  const auto end = static_cast<std::int64_t>(terms_.WidthOf(of));
  // Every position past either end reads the same nothing.
  const std::int64_t start =
      std::clamp<std::int64_t>(HeldValue(position), -width, end);
  const std::int64_t first = std::max<std::int64_t>(start, 0);
  const std::int64_t last = std::clamp<std::int64_t>(start + width, first, end);
  if (first == last) {
    return Make(terms_.Number(0, bits));
  }
  std::vector<TermId> parts;
  const auto join_zeros = [&](std::int64_t count) {
    if (count > 0) {
      parts.push_back(terms_.Number(0, static_cast<std::uint32_t>(count)));
    }
  };
  join_zeros(first - start);
  parts.push_back(terms_.Slice(
      of, static_cast<std::uint32_t>(first),
      static_cast<std::uint32_t>(last - first)));
  join_zeros(start + width - last);
  return Make(terms_.Join(parts));
}

// The block at bit 0 comes out most significant, so the last block cut is the
// first laid.
auto ConstraintProblem::ReverseBlocks(std::int64_t a, std::int64_t block)
    -> std::int64_t {
  if (const auto error = Unevaluated({a})) {
    return *error;
  }
  const TermId of = Value(a);
  const std::uint64_t width = terms_.WidthOf(of);
  const auto size = static_cast<std::uint64_t>(block);
  std::vector<TermId> parts;
  for (std::uint64_t start = 0; start < width; start += size) {
    parts.push_back(terms_.Slice(
        of, static_cast<std::uint32_t>(start),
        static_cast<std::uint32_t>(std::min(size, width - start))));
  }
  std::ranges::reverse(parts);
  return Make(terms_.Join(parts));
}

auto ConstraintProblem::Admits(std::int64_t guard) -> bool {
  if (const auto error = Unevaluated({guard})) {
    Unstated(*error);
    return false;
  }
  return !HeldAs(guard, false);
}

auto ConstraintProblem::HeldAs(std::int64_t term, bool truth) -> bool {
  if (const std::optional<std::uint64_t> number = NumberOf(term)) {
    return (*number != 0) == truth;
  }
  return IsEvaluated(term) && terms_.IsHeld(Truth(term), truth);
}

auto ConstraintProblem::Unselected(std::int64_t condition, bool truth) -> bool {
  return !IsEvaluated(condition) || HeldAs(condition, !truth);
}

void ConstraintProblem::Require(std::int64_t condition) {
  if (const auto error = Unevaluated({condition})) {
    Unstated(*error);
    return;
  }
  hard_.push_back(
      Hard{
          .asks = {.condition = terms_.ComparisonsGathered(Truth(condition))},
          .from_program = true});
}

auto ConstraintProblem::PrimaryAt(std::int64_t primary) const
    -> const ConstraintPrimary& {
  if (primary < 0 || static_cast<std::size_t>(primary) >= primaries_.size()) {
    throw InternalError(
        "ConstraintProblem: a primary that was never made -- please report "
        "this as a bug");
  }
  return primaries_[static_cast<std::size_t>(primary)];
}

auto ConstraintProblem::PrimaryBits(
    std::int64_t first, std::int64_t count, const ErasedReference& declared,
    const ErasedReference& storage) -> std::int64_t {
  primaries_.emplace_back(
      BitsOfStorage{
          .declared = declared.storage,
          .storage = storage.storage,
          .bits = value::BitPositions{
              .lsb = static_cast<std::uint64_t>(first),
              .width = static_cast<std::uint64_t>(count)}});
  return static_cast<std::int64_t>(primaries_.size() - 1);
}

auto ConstraintProblem::PrimarySize(
    const ErasedReference& declared, const ErasedReference& array)
    -> std::int64_t {
  primaries_.emplace_back(
      SizeOfArray{.declared = declared.storage, .array = array.storage});
  return static_cast<std::int64_t>(primaries_.size() - 1);
}

auto ConstraintProblem::PrimaryElements(
    const ErasedReference& declared, const ErasedReference& array)
    -> std::int64_t {
  primaries_.emplace_back(
      ElementsOfArray{.declared = declared.storage, .array = array.storage});
  return static_cast<std::int64_t>(primaries_.size() - 1);
}

auto ConstraintProblem::PrimaryEveryPart(const ErasedReference& declared)
    -> std::int64_t {
  primaries_.emplace_back(EveryPartOfVariable{.declared = declared.storage});
  return static_cast<std::int64_t>(primaries_.size() - 1);
}

auto ConstraintProblem::PrimaryNoPart() -> std::int64_t {
  primaries_.emplace_back(NoPart{});
  return static_cast<std::int64_t>(primaries_.size() - 1);
}

auto ConstraintProblem::Chooses(std::int64_t term) const -> bool {
  return std::visit(
      Overloaded{
          [&](const TermId& id) { return !terms_.ConstantOf(id).has_value(); },
          [](const HeldNumber&) { return false; },
          [](const EvaluationError&) { return true; }},
      Stated(term));
}

auto ConstraintProblem::HeldValue(std::int64_t term) -> std::int64_t {
  const auto words = terms_.ConstantOf(Value(term));
  if (!words.has_value()) {
    throw InternalError(
        "ConstraintProblem: the value of a term the call chooses is asked for "
        "-- please report this as a bug");
  }
  return static_cast<std::int64_t>(words->front());
}

auto ConstraintProblem::PrimaryPlacedBy(std::int64_t position) -> std::int64_t {
  placing_.merge(RandomVariablesRead(position));
  // A position reading nothing but sizes is fixed once they are, which are
  // chosen before the elements they hold (LRM 18.4), so they wait to be
  // chosen and the description is stated again with them held.
  const TermId placed = Value(position);
  std::vector<std::size_t> sized;
  bool only_sizes = true;
  for (const LeafId leaf : terms_.LeavesRead(std::span(&placed, 1))) {
    const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at]);
    if (part != nullptr && variables_[part->variable].size_of.has_value()) {
      sized.push_back(*variables_[part->variable].size_of);
    } else {
      only_sizes = false;
    }
  }
  if (only_sizes) {
    for (const std::size_t array : sized) {
      arrays_[array].awaited = true;
    }
  }
  primaries_.emplace_back(PartPlacedByCall{});
  return static_cast<std::int64_t>(primaries_.size() - 1);
}

void ConstraintProblem::PrimaryMayBe(std::int64_t placed, std::int64_t part) {
  auto& declared = std::get<PartPlacedByCall>(
                       primaries_.at(static_cast<std::size_t>(placed)))
                       .declared;
  for (const void* variable : DeclaredOf(PrimaryAt(part))) {
    if (!std::ranges::contains(declared, variable)) {
      declared.push_back(variable);
    }
  }
}

auto ConstraintProblem::Unplaced(
    std::int64_t primary, std::string_view construct) -> bool {
  const bool placed = std::visit(
      Overloaded{
          [](const BitsOfStorage&) { return false; },
          [](const SizeOfArray&) { return false; },
          [](const ElementsOfArray&) { return false; },
          [](const EveryPartOfVariable&) { return false; },
          // One no position gives a part, past handles that are null, names
          // none (LRM 8.4).
          [](const PartPlacedByCall& s) { return !s.declared.empty(); },
          [](const NoPart&) { return false; }},
      PrimaryAt(primary));
  if (placed && !unplaced_.has_value()) {
    unplaced_ = construct;
  }
  return placed;
}

auto ConstraintProblem::PrimariesAt(std::span<const std::int64_t> primaries)
    const -> std::vector<ConstraintPrimary> {
  std::vector<ConstraintPrimary> out;
  out.reserve(primaries.size());
  for (const std::int64_t primary : primaries) {
    out.push_back(PrimaryAt(primary));
  }
  return out;
}

auto ConstraintProblem::LeavesOf(const ConstraintPrimary& primary) const
    -> std::vector<LeafId> {
  return std::visit(
      Overloaded{
          [&](const BitsOfStorage& s) -> std::vector<LeafId> {
            const auto it = variable_at_.find(s.storage);
            if (it == variable_at_.end()) {
              return {};
            }
            std::vector<LeafId> leaves;
            for (const ChosenPart& part : variables_[it->second].parts) {
              if (part.first >= s.bits.lsb &&
                  part.first < s.bits.lsb + s.bits.width) {
                leaves.push_back(part.leaf);
              }
            }
            return leaves;
          },
          [&](const SizeOfArray& s) -> std::vector<LeafId> {
            const auto it = array_at_.find(s.array);
            if (it == array_at_.end() ||
                !arrays_[it->second].size.has_value()) {
              return {};
            }
            return LeavesOf(variables_[*arrays_[it->second].size]);
          },
          [&](const ElementsOfArray& s) -> std::vector<LeafId> {
            const auto it = array_at_.find(s.array);
            if (it == array_at_.end()) {
              return {};
            }
            return LeavesHeldBy(it->second);
          },
          [](const EveryPartOfVariable&) -> std::vector<LeafId> {
            throw InternalError(
                "ConstraintProblem: an ordering names a whole variable that is "
                "not integral -- please report this as a bug");
          },
          [](const PartPlacedByCall&) -> std::vector<LeafId> {
            throw InternalError(
                "ConstraintProblem: an ordering names a part the call places "
                "-- please report this as a bug");
          },
          [](const NoPart&) -> std::vector<LeafId> { return {}; }},
      primary);
}

void ConstraintProblem::Prefer(
    std::int64_t condition, std::span<const std::int64_t> named) {
  if (const auto error = Unevaluated({condition})) {
    Unstated(*error);
    return;
  }
  soft_.push_back(
      Soft{
          .asks = {.condition = terms_.ComparisonsGathered(Truth(condition))},
          .named = PrimariesAt(named),
          .dropped = terms_.Bool(false)});
}

auto ConstraintProblem::Asked(const Soft& soft) -> Constraint {
  Constraint asked = soft.asks;
  asked.condition = terms_.Or(asked.condition, soft.dropped);
  if (asked.weighing.has_value()) {
    asked.weighing->guard =
        terms_.And(asked.weighing->guard, terms_.Not(soft.dropped));
  }
  return asked;
}

void ConstraintProblem::DisableSoft(std::int64_t target, std::int64_t guard) {
  if (Unplaced(target, "disable soft")) {
    return;
  }
  if (const auto error = Unevaluated({guard})) {
    Unstated(*error);
    return;
  }
  const ConstraintPrimary& disabled = PrimaryAt(target);
  const TermId holds = Truth(guard);
  for (Soft& soft : soft_) {
    if (std::ranges::any_of(soft.named, [&](const ConstraintPrimary& named) {
          return Overlaps(named, disabled);
        })) {
      soft.dropped = terms_.Or(soft.dropped, holds);
    }
  }
}

void ConstraintProblem::SolveBefore(std::int64_t before, std::int64_t after) {
  if (Unplaced(before, "solve ... before") ||
      Unplaced(after, "solve ... before")) {
    return;
  }
  order_.emplace_back(PrimaryAt(before), PrimaryAt(after));
}

auto ConstraintProblem::Distribution(std::int64_t subject, bool is_signed)
    -> std::int64_t {
  distributions_.push_back(
      StatedDistribution{
          .subject = subject,
          .is_signed = is_signed,
          .items = {},
          .default_weight = std::nullopt});
  return static_cast<std::int64_t>(distributions_.size() - 1);
}

void ConstraintProblem::DistributionItem(
    std::int64_t distribution, std::int64_t low, std::int64_t high,
    std::int64_t weight, bool per_value) {
  distributions_.at(static_cast<std::size_t>(distribution))
      .items.push_back(
          StatedItem{
              .low = low,
              .high = high,
              .weight = weight,
              .per_value = per_value});
}

void ConstraintProblem::DistributionDefault(
    std::int64_t distribution, std::int64_t weight) {
  distributions_.at(static_cast<std::size_t>(distribution)).default_weight =
      weight;
}

auto ConstraintProblem::ConstraintOf(
    std::int64_t distribution, std::int64_t guard)
    -> std::optional<Constraint> {
  const auto index = static_cast<std::size_t>(distribution);
  const StatedDistribution& stated = distributions_.at(index);
  std::vector<std::int64_t> read{stated.subject, guard};
  for (const StatedItem& item : stated.items) {
    read.insert(read.end(), {item.low, item.high, item.weight});
  }
  if (stated.default_weight.has_value()) {
    read.push_back(*stated.default_weight);
  }
  if (const auto error = Unevaluated(read)) {
    Unstated(*error);
    return std::nullopt;
  }
  const TermId subject = Value(stated.subject);
  Weighing weighing{
      .distribution = index,
      .subject = subject,
      .is_signed = stated.is_signed,
      .guard = Truth(guard),
      .items = {}};
  TermId named = terms_.Bool(false);
  for (const StatedItem& item : stated.items) {
    const TermId low = Value(item.low);
    const TermId high = Value(item.high);
    const TermId member = terms_.And(
        terms_.Not(Below(subject, low, stated.is_signed)),
        terms_.Not(Below(high, subject, stated.is_signed)));
    named = terms_.Or(named, member);
    weighing.items.push_back(
        {.member = member,
         .weight = Value(item.weight),
         .range = WeighedRange{
             .low = low, .high = high, .per_value = item.per_value}});
  }
  if (stated.default_weight.has_value()) {
    weighing.items.push_back(
        {.member = terms_.Not(named),
         .weight = Value(*stated.default_weight),
         .range = std::nullopt});
  }
  TermId allowed = terms_.Bool(false);
  for (const WeighedItem& item : weighing.items) {
    allowed =
        terms_.Or(allowed, terms_.And(item.member, terms_.AnyBit(item.weight)));
  }
  return Constraint{
      .condition = terms_.Or(terms_.Not(weighing.guard), allowed),
      .weighing = std::move(weighing)};
}

void ConstraintProblem::DistributionRequire(
    std::int64_t distribution, std::int64_t guard) {
  if (auto asks = ConstraintOf(distribution, guard)) {
    hard_.push_back(Hard{.asks = *std::move(asks), .from_program = true});
  }
}

void ConstraintProblem::DistributionPrefer(
    std::int64_t distribution, std::int64_t guard,
    std::span<const std::int64_t> named) {
  if (auto asks = ConstraintOf(distribution, guard)) {
    soft_.push_back(
        Soft{
            .asks = *std::move(asks),
            .named = PrimariesAt(named),
            .dropped = terms_.Bool(false)});
  }
}

auto ConstraintProblem::UniqueSet() -> std::int64_t {
  unique_.emplace_back();
  return static_cast<std::int64_t>(unique_.size() - 1);
}

void ConstraintProblem::UniqueMember(
    std::int64_t set, std::int64_t term, std::int64_t present) {
  unique_.at(static_cast<std::size_t>(set))
      .push_back(UniqueMemberTerm{.term = term, .present = present});
}

// Two members differ where both are members (LRM 18.5.4).
void ConstraintProblem::UniqueRequire(std::int64_t set, std::int64_t guard) {
  const std::vector<UniqueMemberTerm>& members =
      unique_.at(static_cast<std::size_t>(set));
  std::vector<std::int64_t> read{guard};
  for (const UniqueMemberTerm& member : members) {
    read.push_back(member.term);
    read.push_back(member.present);
  }
  if (const auto error = Unevaluated(read)) {
    Unstated(*error);
    return;
  }
  const TermId holds = Truth(guard);
  for (std::size_t i = 0; i < members.size(); ++i) {
    for (std::size_t j = i + 1; j < members.size(); ++j) {
      const TermId both =
          terms_.And(Truth(members[i].present), Truth(members[j].present));
      const TermId same =
          terms_.Equal(Value(members[i].term), Value(members[j].term));
      hard_.push_back(
          Hard{
              .asks =
                  {.condition = terms_.Or(
                       terms_.Not(terms_.And(holds, both)), terms_.Not(same))},
              .from_program = true});
    }
  }
}

auto ConstraintProblem::CallGenerator() -> DrawRng& {
  if (!call_generator_.has_value()) {
    call_generator_ = generator_->Split();
  }
  return *call_generator_;
}

void ConstraintProblem::RestartChangedCycles() {
  // The constraints on a cyclic variable are every hard or soft constraint
  // reading some of it, and they are the last call's where their text is.
  struct ConstraintsOnIt {
    std::vector<TermId> hard;
    std::vector<TermId> soft;
  };
  std::map<std::size_t, ConstraintsOnIt> compared;
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    const Variable& variable = variables_[v];
    if (variable.cycle != nullptr &&
        compared_cycles_.insert(variable.cycle).second) {
      const TermId value = Value(variable.term);
      compared.emplace(v, ConstraintsOnIt{.hard = {value}, .soft = {value}});
    }
  }
  if (compared.empty()) {
    return;
  }
  const auto add_where_read = [&](TermId condition,
                                  std::vector<TermId> ConstraintsOnIt::* side) {
    std::set<std::size_t> variables;
    for (const LeafId leaf : terms_.LeavesRead(std::span(&condition, 1))) {
      if (const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at])) {
        variables.insert(part->variable);
      }
    }
    for (const std::size_t v : variables) {
      if (const auto it = compared.find(v); it != compared.end()) {
        (it->second.*side).push_back(condition);
      }
    }
  };
  for (const Hard& hard : hard_) {
    add_where_read(hard.asks.condition, &ConstraintsOnIt::hard);
  }
  for (const Soft& soft : soft_) {
    add_where_read(Asked(soft).condition, &ConstraintsOnIt::soft);
  }
  for (const auto& [v, on_it] : compared) {
    std::size_t signature = NumberedTerms::Hash{}(terms_.Numbered(on_it.hard));
    base::HashCombine(
        signature, NumberedTerms::Hash{}(terms_.Numbered(on_it.soft)));
    variables_[v].cycle->ConstrainedBy(signature, CallGenerator());
  }
}

auto ConstraintProblem::ChooseCycles(TiedVariables& tied) -> bool {
  for (const std::size_t v : tied.variables) {
    const Variable& variable = variables_[v];
    ConstraintCycle* cycle = variable.cycle;
    if (cycle == nullptr) {
      continue;
    }
    const TermId value = Value(variable.term);
    const std::uint32_t width = terms_.WidthOf(value);
    // The value at a position of the cycle: the member at that position for a
    // variable of an enumerated type, which runs through its members, and the
    // position itself for any other.
    const auto value_at = [&](std::uint64_t position) -> std::optional<TermId> {
      if (!variable.members.has_value()) {
        return terms_.Number(position, width);
      }
      return (*variable.members)[position].transform(
          [&](const TermValue& member) {
            return terms_.Constant(member, width);
          });
    };
    const auto position_of = [&](const TermValue& drawn) -> std::uint64_t {
      if (!variable.members.has_value()) {
        return drawn.front();
      }
      const auto at = std::ranges::find(*variable.members, drawn);
      return static_cast<std::uint64_t>(at - variable.members->begin());
    };
    // A variable no constraint reaches takes the permutation's next position.
    // One a constraint reaches, or some of which is held, takes a position
    // drawn uniformly among those that allows and this permutation has not yet
    // taken, which is a random permutation of the allowed values (LRM 18.4.2).
    const ChosenPart& first = variable.parts.front();
    const bool constrained =
        first.width != width ||
        std::ranges::binary_search(
            terms_.LeavesRead(tied.conditions), first.leaf);
    const auto choose = [&]() -> std::optional<LeafTerms> {
      if (!constrained) {
        return LeafTerms{
            {first.leaf, value_at(cycle->ValueAt(cycle->Cursor())).value()}};
      }
      std::vector<TermId> untaken = tied.conditions;
      for (const std::uint64_t taken :
           std::set(cycle->Taken().begin(), cycle->Taken().end())) {
        if (const std::optional<TermId> at = value_at(taken)) {
          untaken.push_back(terms_.Not(terms_.Equal(value, *at)));
        }
      }
      return Draw(untaken, LeavesOf(variable));
    };
    std::optional<LeafTerms> chosen = choose();
    if (!chosen.has_value()) {
      // None left in this permutation meets the constraints, so another is
      // begun (LRM 18.4.2).
      cycle->Restart(CallGenerator());
      chosen = choose();
    }
    if (!chosen.has_value()) {
      return false;
    }
    cycled_.emplace_back(cycle, position_of(ValueWith(value, *chosen)));
    Choose(tied, *chosen);
  }
  return true;
}

void ConstraintProblem::AddNested(const value::ObjectRef& nested) {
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

auto ConstraintProblem::JoinsElementsOf(
    const ErasedReference& array, const RandomPart& part, ArrayResizer resize,
    bool chosen, std::optional<std::int64_t> within) -> std::int64_t {
  const std::int64_t index =
      DeclareArray(array, part, std::move(resize), chosen, within);
  RandomArray& joined = arrays_.at(static_cast<std::size_t>(index));
  joined.joins_later = joined.enabled;
  return index;
}

auto ConstraintProblem::JoinsLater(std::int64_t array) const -> bool {
  for (std::optional<std::size_t> at = static_cast<std::size_t>(array);
       at.has_value(); at = arrays_[*at].within) {
    if (arrays_[*at].joins_later) {
      return true;
    }
  }
  return false;
}

auto ConstraintProblem::ConstrainingOrder() const -> std::vector<GcObject*> {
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

auto ConstraintProblem::Solve() -> bool {
  const base::SourceLocationScope bound(written_at_);
  if (unplaced_.has_value()) {
    throw SimulationError(
        "'{}' names a part of a random variable at a position the call "
        "chooses",
        *unplaced_);
  }
  PartAtOrderings();
  answer_.clear();
  cycled_.clear();
  const LeavesOfConstraints read = EveryLeafRead();
  const std::vector<std::uint32_t> group = Groups(read);
  const std::vector<std::size_t> height = Heights();
  std::vector<bool> named(meanings_.size(), false);
  std::map<std::uint32_t, TiedVariables> tied;
  for (std::size_t i = 0; i < hard_.size(); ++i) {
    const Hard& hard = hard_[i];
    if (hard.from_program) {
      for (const LeafId leaf : terms_.LeavesNamed(TermsOf(hard.asks))) {
        named[leaf.at] = true;
      }
    }
    // A constraint reading nothing the call chooses is a check of the values
    // held (LRM 18.11.1).
    if (read.hard[i].empty()) {
      if (terms_.IsHeld(hard.asks.condition, false)) {
        return false;
      }
      continue;
    }
    TiedVariables& at = tied[group[read.hard[i].front().at]];
    at.conditions.push_back(hard.asks.condition);
    if (hard.asks.weighing.has_value()) {
      at.weighings.push_back(*hard.asks.weighing);
    }
  }
  // A soft constraint stated later outranks one stated earlier (LRM
  // 18.5.13.1).
  for (std::size_t i = soft_.size(); i-- > 0;) {
    if (!read.soft[i].empty()) {
      tied[group[read.soft[i].front().at]].soft.push_back(Asked(soft_[i]));
    }
  }
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (!variables_[v].parts.empty()) {
      tied[group[variables_[v].parts.front().leaf.at]].variables.push_back(v);
    }
  }
  return std::ranges::all_of(tied, [&](auto& each) {
    return SolveTied(std::move(each.second), height, named);
  });
}

void ConstraintProblem::Choose(TiedVariables& tied, const LeafTerms& chosen) {
  answer_.insert(chosen.begin(), chosen.end());
  std::vector<TermId*> terms;
  const auto add = [&](TermId& term) { terms.push_back(&term); };
  std::ranges::for_each(tied.conditions, add);
  for (Weighing& weighing : tied.weighings) {
    VisitTermsOfWeighing(weighing, add);
  }
  for (Constraint& soft : tied.soft) {
    VisitTermsOfConstraint(soft, add);
  }
  terms_.Substitute(terms, chosen);
}

auto ConstraintProblem::SolveTied(
    TiedVariables tied, std::span<const std::size_t> height,
    std::vector<bool>& named) -> bool {
  // What each soft constraint names is read off its text as stated, since a
  // value chosen can take a name out of it.
  std::vector<std::vector<LeafId>> named_by_soft;
  named_by_soft.reserve(tied.soft.size());
  for (const Constraint& soft : tied.soft) {
    named_by_soft.push_back(terms_.LeavesNamed(TermsOf(soft)));
  }
  if (!ChooseCycles(tied)) {
    return false;
  }
  // The soft constraints are kept where they can be, the first ranked first.
  // One not kept is as though it were never stated (LRM 18.5.13), so it weighs
  // nothing either.
  if (!tied.soft.empty()) {
    std::vector<TermId> ranked;
    ranked.reserve(tied.soft.size());
    for (const Constraint& soft : tied.soft) {
      ranked.push_back(soft.condition);
    }
    const std::optional<std::vector<bool>> kept =
        KeptAmong(terms_, tied.conditions, ranked, work_);
    if (!kept.has_value()) {
      return false;
    }
    for (std::size_t i = 0; i < tied.soft.size(); ++i) {
      if (!(*kept)[i]) {
        continue;
      }
      const Constraint& soft = tied.soft[i];
      tied.conditions.push_back(soft.condition);
      if (soft.weighing.has_value()) {
        tied.weighings.push_back(*soft.weighing);
      }
      for (const LeafId leaf : named_by_soft[i]) {
        named[leaf.at] = true;
      }
    }
    tied.soft.clear();
  }

  // A size no hard constraint of the program names, and no soft one the
  // answer keeps, keeps the length the array had (LRM 18.4).
  LeafTerms kept_lengths;
  for (const std::size_t v : tied.variables) {
    const Variable& variable = variables_[v];
    if (!variable.size_of.has_value()) {
      continue;
    }
    const LeafId size = variable.parts.front().leaf;
    if (!named[size.at]) {
      kept_lengths.emplace(
          size,
          terms_.Number(
              length_before_.at(arrays_[*variable.size_of].part), kSizeWidth));
    }
  }
  if (!kept_lengths.empty()) {
    Choose(tied, kept_lengths);
  }

  // A subject the call does not choose has nothing left to weigh.
  std::erase_if(tied.weighings, [&](const Weighing& weighing) {
    return terms_.ConstantOf(weighing.subject).has_value();
  });
  std::ranges::sort(tied.weighings, {}, &Weighing::distribution);

  // The sets are drawn from the highest parts to those of height zero. That
  // last one is drawn whatever is left in it, since only then is every
  // distribution's subject complete and every constraint decided.
  std::map<std::size_t, std::vector<LeafId>, std::greater<>> sets;
  sets.try_emplace(0);
  for (const std::size_t v : tied.variables) {
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      if (!answer_.contains(leaf)) {
        sets[height[leaf.at]].push_back(leaf);
      }
    }
  }
  for (const auto& [set, leaves] : sets) {
    // Every distribution of a value complete once this set is drawn weighs it
    // first (LRM 18.5.3).
    std::vector<Weighing> due;
    std::vector<Weighing> later;
    for (Weighing& weighing : tied.weighings) {
      const bool complete = std::ranges::all_of(
          terms_.LeavesRead(std::span(&weighing.subject, 1)),
          [&](LeafId leaf) { return height[leaf.at] >= set; });
      (complete ? due : later).push_back(std::move(weighing));
    }
    tied.weighings = std::move(later);
    if (!WeighAll(tied.conditions, std::move(due), leaves)) {
      return false;
    }
    const std::optional<LeafTerms> drawn = Draw(tied.conditions, leaves);
    if (!drawn.has_value()) {
      return false;
    }
    // Only a set still to be drawn reads what this one came to.
    if (set == 0) {
      answer_.insert(drawn->begin(), drawn->end());
    } else {
      Choose(tied, *drawn);
    }
  }
  return true;
}

auto ConstraintProblem::WeighAll(
    std::vector<TermId>& conditions, std::vector<Weighing> due,
    std::span<const LeafId> set) -> bool {
  while (!due.empty()) {
    std::vector<Weighing> unknown;
    for (Weighing& weighing : due) {
      if (auto candidates = Candidates(conditions, weighing)) {
        Pick(conditions, *std::move(candidates));
      } else {
        unknown.push_back(std::move(weighing));
      }
    }
    // An item picked can be what settles the numbers of another distribution.
    const bool picked = unknown.size() < due.size();
    due = std::move(unknown);
    if (picked) {
      continue;
    }

    // The distributions taking no item from another by what their numbers come
    // to have them settled first, so each picks among every item it could.
    // Where each takes one, no order keeps the weights of all, and the first
    // stated is settled alone, which keeps its own.
    std::vector<std::size_t> first;
    for (std::size_t at = 0; at < due.size(); ++at) {
      if (!TakesAnItem(conditions, due, at)) {
        first.push_back(at);
      }
    }
    if (first.empty()) {
      first.push_back(0);
    }
    std::vector<TermId> read;
    for (const std::size_t at : first) {
      read.push_back(due[at].guard);
      std::ranges::copy(NumbersOf(due[at]), std::back_inserter(read));
    }
    std::vector<LeafId> asked = terms_.LeavesRead(read);
    asked.insert(asked.end(), set.begin(), set.end());
    std::ranges::sort(asked);
    const auto repeated = std::ranges::unique(asked);
    asked.erase(repeated.begin(), repeated.end());
    const std::optional<LeafTerms> drawn = Draw(conditions, asked);
    if (!drawn.has_value()) {
      return false;
    }
    for (const std::size_t at : first) {
      // Numbers that take no item alone can take one beside those just held.
      if (at != first.front() && TakesAnItem(conditions, due, at)) {
        continue;
      }
      Weighing& weighing = due[at];
      Weighing settled = weighing;
      std::vector<TermId*> terms{&settled.guard};
      VisitNumbers(settled, [&](TermId& number) { terms.push_back(&number); });
      terms_.Substitute(terms, *drawn);
      conditions.push_back(terms_.Equal(weighing.guard, settled.guard));
      // The weights of a distribution that is not asked for weigh nothing, so
      // they are left as they are.
      if (terms_.IsHeld(settled.guard, true)) {
        const std::vector<TermId> numbers = NumbersOf(weighing);
        const std::vector<TermId> values = NumbersOf(settled);
        for (std::size_t i = 0; i < numbers.size(); ++i) {
          conditions.push_back(terms_.Equal(numbers[i], values[i]));
        }
      }
      weighing = std::move(settled);
    }
  }
  return true;
}

auto ConstraintProblem::TakesAnItem(
    std::span<const TermId> conditions, std::span<const Weighing> due,
    std::size_t at) -> bool {
  if (due.size() == 1) {
    return false;
  }
  std::vector<std::vector<TermId>> items;
  std::size_t most_items = 0;
  for (const Weighing& weighing : due) {
    items.push_back(ItemsLeft(conditions, weighing));
    most_items = std::max(most_items, items.back().size());
  }
  const std::optional<std::vector<TermId>> ways =
      WaysToSettle(conditions, due[at]);
  if (!ways.has_value()) {
    return LeavesFewerValues(conditions, due, items, at);
  }
  std::vector<std::size_t> others;
  std::vector<TermId> guards;
  for (std::size_t other = 0; other < due.size(); ++other) {
    if (other != at) {
      others.push_back(other);
      guards.push_back(due[other].guard);
    }
  }
  return std::ranges::any_of(*ways, [&](TermId numbers) {
    std::vector<TermId> beside(conditions.begin(), conditions.end());
    beside.push_back(numbers);
    const std::vector<bool> asked =
        PossibleAmong(terms_, beside, guards, work_);
    // One answer holding an item of each shows at once that none of these is
    // taken; only where there is none is each asked about.
    std::vector<TermId> together;
    std::vector<std::vector<TermId>> apart;
    for (std::size_t nth = 0; nth < most_items; ++nth) {
      TermId all = terms_.Bool(true);
      std::vector<TermId>& each = apart.emplace_back();
      for (std::size_t i = 0; i < others.size(); ++i) {
        if (asked[i] && nth < items[others[i]].size()) {
          each.push_back(items[others[i]][nth]);
          all = terms_.And(all, each.back());
        }
      }
      together.push_back(all);
    }
    const std::vector<bool> held =
        PossibleAmong(terms_, beside, together, work_);
    std::vector<TermId> doubtful;
    for (std::size_t nth = 0; nth < most_items; ++nth) {
      if (!held[nth]) {
        std::ranges::copy(apart[nth], std::back_inserter(doubtful));
      }
    }
    return std::ranges::contains(
        PossibleAmong(terms_, beside, doubtful, work_), false);
  });
}

auto ConstraintProblem::LeavesFewerValues(
    std::span<const TermId> conditions, std::span<const Weighing> due,
    std::span<const std::vector<TermId>> items, std::size_t at) -> bool {
  // Where the distribution is not asked for, its bounds and weights come to
  // one thing.
  const Weighing& weighing = due[at];
  std::vector<TermId> counted{weighing.guard};
  for (const TermId number : NumbersOf(weighing)) {
    counted.push_back(terms_.Select(
        weighing.guard, number, terms_.Number(0, terms_.WidthOf(number))));
  }
  const auto values_beside = [&](TermId more) {
    std::vector<TermId> beside(conditions.begin(), conditions.end());
    beside.push_back(more);
    return CountValues(terms_, beside, counted, work_);
  };
  for (std::size_t other = 0; other < due.size(); ++other) {
    if (other == at) {
      continue;
    }
    const std::optional<Natural> asked = values_beside(due[other].guard);
    // An item is picked only where its distribution is asked for, so the
    // values beside it are among those beside the guard, and all of them where
    // there are as many.
    if (!asked.has_value() ||
        std::ranges::any_of(items[other], [&](TermId item) {
          return values_beside(item) != asked;
        })) {
      return true;
    }
  }
  return false;
}

auto ConstraintProblem::ItemsLeft(
    std::span<const TermId> conditions, const Weighing& weighing)
    -> std::vector<TermId> {
  std::vector<TermId> items;
  items.reserve(weighing.items.size());
  for (const WeighedItem& item : weighing.items) {
    items.push_back(terms_.And(
        weighing.guard, terms_.And(item.member, terms_.AnyBit(item.weight))));
  }
  Keep(items, PossibleAmong(terms_, conditions, items, work_));
  return items;
}

auto ConstraintProblem::WaysToSettle(
    std::span<const TermId> conditions, const Weighing& weighing)
    -> std::optional<std::vector<TermId>> {
  // Enough for a weight of a few bits; past it, counting costs less than asking
  // about each.
  constexpr std::size_t kMostValues = 16;
  const std::vector<TermId> numbers = NumbersOf(weighing);
  std::vector<TermId> asked(conditions.begin(), conditions.end());
  asked.push_back(weighing.guard);
  const auto values = ValuesUpTo(terms_, asked, numbers, kMostValues, work_);
  if (!values.has_value()) {
    return std::nullopt;
  }
  std::vector<TermId> ways;
  const TermId not_asked = terms_.Not(weighing.guard);
  if (PossibleAmong(terms_, conditions, std::span(&not_asked, 1), work_)
          .front()) {
    ways.push_back(not_asked);
  }
  for (const std::vector<TermValue>& each : *values) {
    TermId way = weighing.guard;
    for (std::size_t i = 0; i < numbers.size(); ++i) {
      const TermId value = terms_.Constant(each[i], terms_.WidthOf(numbers[i]));
      way = terms_.And(way, terms_.Equal(numbers[i], value));
    }
    ways.push_back(way);
  }
  return ways;
}

auto ConstraintProblem::KnownValues(
    std::span<const TermId> conditions, std::span<const TermId> numbers)
    -> std::optional<std::vector<TermValue>> {
  std::vector<TermValue> held;
  for (const TermId number : numbers) {
    if (const auto words = terms_.ConstantOf(number)) {
      held.emplace_back(words->begin(), words->end());
    } else {
      held.emplace_back(value::WordCountForBits(terms_.WidthOf(number)), 0);
    }
  }
  if (std::ranges::all_of(numbers, [&](TermId number) {
        return terms_.ConstantOf(number).has_value();
      })) {
    return held;
  }
  auto values = ValuesUpTo(terms_, conditions, numbers, 1, work_);
  if (!values.has_value()) {
    return std::nullopt;
  }
  return values->empty() ? held : std::move(values->front());
}

auto ConstraintProblem::Candidates(
    std::span<const TermId> conditions, const Weighing& weighing)
    -> std::optional<std::vector<WeightedValues>> {
  std::vector<WeightedValues> candidates;
  const auto asked = KnownValues(conditions, std::span(&weighing.guard, 1));
  if (!asked.has_value()) {
    return std::nullopt;
  }
  if (asked->front().front() == 0) {
    return candidates;
  }
  const auto numbers = KnownValues(conditions, NumbersOf(weighing));
  if (!numbers.has_value()) {
    return std::nullopt;
  }
  // A range's bounds in the order it compares them: a signed bound has its
  // sign bit turned over, which orders two's complement values as unsigned
  // ones.
  const std::uint32_t sign = terms_.WidthOf(weighing.subject) - 1;
  const auto ordered = [&](TermValue bound) {
    if (weighing.is_signed) {
      bound[sign / kWordBits] ^= std::uint64_t{1} << (sign % kWordBits);
    }
    return Natural::FromWords(bound);
  };
  auto next = numbers->begin();
  for (const WeighedItem& item : weighing.items) {
    Natural count{1};
    if (item.range.has_value()) {
      const Natural first = ordered(*next++);
      const Natural last = ordered(*next++);
      if (item.range->per_value) {
        count = last < first ? Natural{} : last - first + Natural{1};
      }
    }
    Natural weight = Natural::FromWords(*next++) * count;
    if (!weight.IsZero()) {
      candidates.push_back(
          WeightedValues{.member = item.member, .weight = std::move(weight)});
    }
  }
  return candidates;
}

void ConstraintProblem::Pick(
    std::vector<TermId>& conditions, std::vector<WeightedValues> candidates) {
  // An item the constraints leave no value of is out of the weighing. The
  // distribution is itself one of them, so they leave some value of the last
  // item standing wherever they leave the call an answer.
  while (candidates.size() > 1) {
    Natural total;
    for (const WeightedValues& candidate : candidates) {
      total = total + candidate.weight;
    }
    Natural point = Natural::DrawBelow(CallGenerator(), total);
    std::size_t picked = 0;
    while (!(point < candidates[picked].weight)) {
      point = point - candidates[picked].weight;
      ++picked;
    }
    const TermId member = candidates[picked].member;
    if (PossibleAmong(terms_, conditions, std::span(&member, 1), work_)
            .front()) {
      conditions.push_back(member);
      return;
    }
    candidates.erase(candidates.begin() + static_cast<std::ptrdiff_t>(picked));
  }
  for (const WeightedValues& last : candidates) {
    conditions.push_back(last.member);
  }
}

auto ConstraintProblem::Draw(
    std::span<const TermId> conditions, std::span<const LeafId> leaves)
    -> std::optional<LeafTerms> {
  std::vector<TermId> asked;
  asked.reserve(leaves.size());
  for (const LeafId leaf : leaves) {
    asked.push_back(terms_.TermOf(leaf));
  }
  const std::optional<DrawnValues> drawn =
      DrawValues(terms_, conditions, asked, work_, CallGenerator());
  if (!drawn.has_value()) {
    return std::nullopt;
  }
  if (!drawn->uniform) {
    ReportUnequalChances();
  }
  LeafTerms chosen;
  for (std::size_t i = 0; i < leaves.size(); ++i) {
    chosen.emplace(
        leaves[i], terms_.Constant(drawn->values[i], terms_.WidthOf(asked[i])));
  }
  return chosen;
}

void ConstraintProblem::ReportUnequalChances() {
  const RandomizeSettings& settings = runtime_->Randomize();
  if (settings.UniformOnly()) {
    throw SimulationError::LimitOfTheTool(
        "'randomize' cannot give every solution of its constraints an equal "
        "chance within the work a call may do");
  }
  const std::array notes{
      base::DiagMessage(
          "every value it gives meets the constraints, though some solutions "
          "may be rare or never chosen"),
      base::DiagMessage(
          "to stop here instead, run with '+{}'",
          RandomizeSettings::kUniformOnlyOption)};
  runtime_->Diagnostic().ReportOnce(
      Severity::kWarning,
      base::DiagMessage(
          "'randomize' cannot give every solution of its constraints an equal "
          "chance within the work a call may do"),
      notes);
}

auto ConstraintProblem::Orderings() const -> std::vector<Precedence> {
  std::vector<Precedence> orderings;
  for (const auto& [before, after] : order_) {
    orderings.push_back(
        Precedence{.first = LeavesOf(before), .after = LeavesOf(after)});
  }
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    if (arrays_[a].size.has_value()) {
      orderings.push_back(
          Precedence{
              .first = LeavesOf(variables_[*arrays_[a].size]),
              .after = LeavesHeldBy(a)});
    }
  }
  return orderings;
}

auto ConstraintProblem::Groups(const LeavesOfConstraints& read) const
    -> std::vector<std::uint32_t> {
  EquivalenceClasses classes(static_cast<std::uint32_t>(meanings_.size()));
  // The parts of a variable are drawn together, those no constraint reads
  // among them.
  for (const Variable& variable : variables_) {
    JoinAll(classes, LeavesOf(variable));
  }
  for (const auto* constraints : {&read.hard, &read.soft}) {
    for (const std::vector<LeafId>& leaves : *constraints) {
      JoinAll(classes, leaves);
    }
  }
  // An ordering's two sides are drawn together.
  for (const Precedence& ordering : Orderings()) {
    std::vector<LeafId> both = ordering.first;
    both.insert(both.end(), ordering.after.begin(), ordering.after.end());
    JoinAll(classes, both);
  }
  return classes.Leaders();
}

auto ConstraintProblem::Heights() const -> std::vector<std::size_t> {
  const std::vector<Precedence> orderings = Orderings();
  std::vector<Raise> above;
  above.reserve(orderings.size());
  for (const Precedence& ordering : orderings) {
    above.push_back(
        Raise{.from = ordering.after, .to = ordering.first, .by = 1});
  }
  std::vector<std::size_t> height(meanings_.size(), 0);
  const auto above_the_last = [&](std::size_t v) {
    for (const LeafId leaf : LeavesOf(variables_[v])) {
      height[leaf.at] = 1;
    }
  };
  for (const RandomArray& array : arrays_) {
    if (array.size.has_value()) {
      above_the_last(*array.size);
    }
  }
  for (const std::size_t v : Awaited()) {
    above_the_last(v);
  }
  if (RaiseAlong(above, height)) {
    return height;
  }
  // A circle is an error (LRM 18.5.9, 18.5.11); where the stated orderings
  // close none alone, a size closes it, which is chosen before its elements.
  const base::SourceLocationScope bound(written_at_);
  std::vector<std::size_t> stated(height.size(), 0);
  if (!RaiseAlong(std::span(above).first(order_.size()), stated)) {
    throw SimulationError(
        "the 'solve ... before' orderings in force order a random variable "
        "before itself");
  }
  throw SimulationError(
      "the 'solve ... before' orderings in force order an element of an array "
      "before the array's size, which is chosen before the elements it holds");
}

auto ConstraintProblem::Precedences(const LeavesOfConstraints& read) const
    -> std::vector<Precedence> {
  std::vector<Precedence> precedences = Orderings();
  // Each other random variable of a constraint reading a value not yet known
  // is chosen a step after the variables the value waits for, which are state
  // variables to the constraint once held (LRM 18.5.11).
  for (const auto* constraints : {&read.hard, &read.soft}) {
    for (const std::vector<LeafId>& leaves : *constraints) {
      std::unordered_set<std::size_t> awaited;
      for (const LeafId leaf : leaves) {
        if (const AwaitedValue* unknown = AwaitedAt(leaf)) {
          awaited.insert(unknown->awaits.begin(), unknown->awaits.end());
        }
      }
      if (awaited.empty()) {
        continue;
      }
      std::vector<LeafId> first;
      for (const std::size_t v : awaited) {
        std::ranges::copy(LeavesOf(variables_[v]), std::back_inserter(first));
      }
      std::vector<LeafId> after;
      for (const LeafId leaf : leaves) {
        const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at]);
        if (part != nullptr && !awaited.contains(part->variable)) {
          after.push_back(leaf);
        }
      }
      precedences.push_back(
          Precedence{
              .first = std::move(first),
              .after = std::move(after),
              .steps = 1});
    }
  }
  return precedences;
}

auto ConstraintProblem::Depths(std::span<const Precedence> precedences) const
    -> std::vector<std::size_t> {
  std::vector<Raise> behind;
  behind.reserve(precedences.size());
  for (const Precedence& each : precedences) {
    behind.push_back(
        Raise{.from = each.first, .to = each.after, .by = each.steps});
  }
  std::vector<std::size_t> depth(meanings_.size(), 0);
  if (RaiseAlong(behind, depth)) {
    return depth;
  }
  const base::SourceLocationScope bound(written_at_);
  throw SimulationError(
      "the orderings in force order a random variable before itself; a "
      "variable handed to a function, or read by any value the program "
      "computes, is chosen before the other variables of the constraint "
      "reading the result");
}

void ConstraintProblem::Commit() {
  for (const Variable& variable : variables_) {
    if (!variable.parts.empty() && !variable.size_of.has_value()) {
      WriteDrawn(variable);
    }
  }
  for (const auto& [cycle, value] : held_cycles_) {
    cycle->Take(value, CallGenerator());
  }
  for (const auto& [cycle, value] : cycled_) {
    cycle->Take(value, CallGenerator());
  }
  // An element the call dropped, in its answer or in a step, is gone, and one
  // the array holds at its position later is a new element (LRM 18.4). The
  // cycles a dropped element ran through are forgotten once nothing above
  // takes from them. An array ends the call holding the count drawn for its
  // size, or what it holds now where the call draws none.
  std::vector<std::pair<std::size_t, std::uint64_t>> sizes;
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    const RandomArray& array = arrays_[a];
    if (!array.enabled) {
      continue;
    }
    std::size_t count = array.resize.count();
    if (array.size.has_value()) {
      count = DrawnCount(variables_[*array.size]);
      sizes.emplace_back(a, count);
    }
    array.part.owner->ForgetFrom(array.part.path, count);
  }
  ResizeArrays(std::move(sizes));
}

}  // namespace lyra::runtime
