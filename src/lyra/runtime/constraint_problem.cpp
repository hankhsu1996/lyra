#include "lyra/runtime/constraint_problem.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <map>
#include <memory>
#include <numeric>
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
#include "lyra/runtime/constraint_bdd.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_sampler.hpp"
#include "lyra/runtime/constraint_sat.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

auto WidthOf(const value::ValueType& type) -> std::uint64_t {
  const value::IntegralValueType* integral = type.AsIntegral();
  if (integral == nullptr) {
    throw InternalError(
        "ConstraintProblem: a constraint reads a value that is not integral -- "
        "please report this as a bug");
  }
  return integral->Shape().width;
}

auto WordsFor(std::uint64_t width) -> std::size_t {
  return static_cast<std::size_t>((width + 63) / 64);
}

// Each member of `members` as its bits, low bit first, in declared order; none
// for a member holding x or z, which no constraint gives a variable (LRM
// 18.3).
auto MemberBits(const value::Enumeration& members)
    -> std::vector<std::optional<std::vector<bool>>> {
  std::vector<std::optional<std::vector<bool>>> out;
  for (std::size_t position = 0; position < members.Count(); ++position) {
    const value::ConstIntegralView member = members.MemberAt(position);
    if (std::ranges::any_of(
            member.unknown, [](std::uint64_t word) { return word != 0; })) {
      out.emplace_back(std::nullopt);
      continue;
    }
    std::vector<bool> bits(members.width);
    for (std::uint64_t i = 0; i < members.width; ++i) {
      bits[i] = ((member.value[i / 64] >> (i % 64)) & 1U) != 0;
    }
    out.emplace_back(std::move(bits));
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

// The bits of a value of `type` at `value`, an unknown bit read as zero
// (LRM 18.3: constraints are two-state).
auto BitsOf(const void* value, const value::ValueType& type)
    -> std::vector<bool> {
  const std::uint64_t width = WidthOf(type);
  std::vector<std::uint64_t> words(WordsFor(width), 0);
  std::vector<std::uint64_t> unknown(WordsFor(width), 0);
  const value::ValueOperations operations = IntegralOperationsOf(type);
  operations.functions->write_to_stream(
      operations, value,
      value::IntegralView{.value = words, .unknown = unknown, .width = width},
      0);
  std::vector<bool> bits(width);
  for (std::uint64_t i = 0; i < width; ++i) {
    const std::uint64_t word = i / 64;
    const std::uint64_t bit = i % 64;
    const bool known = ((unknown[word] >> bit) & 1U) == 0;
    bits[i] = known && ((words[word] >> bit) & 1U) != 0;
  }
  return bits;
}

// Forward: writes `bits`, the least significant first, into the storage
// `lent` names, of the integral type `type`, as an assignment is written; only
// the bits `chosen` names where it names some, every other bit, an unknown one
// included, keeping what it holds.
void WriteBits(
    const ErasedReference& lent, const value::ValueType& type,
    const std::vector<bool>& bits,
    const std::optional<std::vector<bool>>& chosen = std::nullopt);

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

void WriteBits(
    const ErasedReference& lent, const value::ValueType& type,
    const std::vector<bool>& bits,
    const std::optional<std::vector<bool>>& chosen) {
  const std::uint64_t width = WidthOf(type);
  std::vector<std::uint64_t> words(WordsFor(width), 0);
  std::vector<std::uint64_t> unknown(WordsFor(width), 0);
  const value::ValueOperations operations = IntegralOperationsOf(type);
  if (chosen.has_value()) {
    operations.functions->write_to_stream(
        operations, lent.storage,
        value::IntegralView{.value = words, .unknown = unknown, .width = width},
        0);
  }
  for (std::uint64_t i = 0; i < width; ++i) {
    if (chosen.has_value() && !(*chosen)[i]) {
      continue;
    }
    const std::uint64_t bit = std::uint64_t{1} << (i % 64);
    unknown[i / 64] &= ~bit;
    if (bits[i]) {
      words[i / 64] |= bit;
    } else {
      words[i / 64] &= ~bit;
    }
  }
  Scratch value(type);
  operations.functions->read_from_stream(
      operations,
      value::ConstIntegralView{
          .value = words, .unknown = unknown, .width = width},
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
      written_at_(at),
      generator_(&generator) {
}

ConstraintProblem::~ConstraintProblem() = default;

auto ConstraintProblem::Stated(std::int64_t term) const -> const StatedTerm& {
  if (term < 0 || static_cast<std::size_t>(term) >= terms_.size()) {
    throw InternalError(
        "ConstraintProblem: a term that was never made -- please report this "
        "as a bug");
  }
  return terms_[static_cast<std::size_t>(term)];
}

auto ConstraintProblem::Bits(std::int64_t term) const -> const CircuitBits& {
  const auto* bits = std::get_if<CircuitBits>(&Stated(term));
  if (bits == nullptr) {
    throw InternalError(
        "ConstraintProblem: the bits of a term with no value are read -- "
        "please report this as a bug");
  }
  return *bits;
}

auto ConstraintProblem::Make(StatedTerm stated) -> std::int64_t {
  terms_.push_back(std::move(stated));
  return static_cast<std::int64_t>(terms_.size() - 1);
}

auto ConstraintProblem::Unevaluated(std::initializer_list<std::int64_t> terms)
    const -> std::optional<std::int64_t> {
  return Unevaluated(std::span<const std::int64_t>(terms.begin(), terms.end()));
}

auto ConstraintProblem::Unevaluated(std::span<const std::int64_t> terms) const
    -> std::optional<std::int64_t> {
  const auto found = std::ranges::find_if(terms, [&](std::int64_t term) {
    return std::holds_alternative<EvaluationError>(Stated(term));
  });
  if (found == terms.end()) {
    return std::nullopt;
  }
  return *found;
}

auto ConstraintProblem::HeldFalse(std::int64_t term) -> bool {
  return std::holds_alternative<CircuitBits>(Stated(term)) &&
         Truth(term) == kFalseLiteral;
}

auto ConstraintProblem::HeldTrue(std::int64_t term) -> bool {
  return std::holds_alternative<CircuitBits>(Stated(term)) &&
         Truth(term) == kTrueLiteral;
}

// One error is reported, the first the last statement meets, which is all the
// clause asks of a guard that evaluates to one (LRM 18.5.12). One an earlier
// statement meets is met at values a step has yet to choose, which are not the
// values the constraint reads (LRM 18.5.11).
void ConstraintProblem::Unstated(std::int64_t term) {
  std::visit(
      Overloaded{
          [](const CircuitBits&) {
            throw InternalError(
                "ConstraintProblem: a term with a value is set aside -- please "
                "report this as a bug");
          },
          [&](const EvaluationError& error) {
            if (!statement_error_.has_value()) {
              statement_error_ = error;
            }
          }},
      Stated(term));
}

auto ConstraintProblem::SameWidth(std::int64_t a, std::int64_t b) const
    -> const CircuitBits& {
  if (Bits(a).size() != Bits(b).size()) {
    throw InternalError(
        "ConstraintProblem: an operation over terms of two widths -- please "
        "report this as a bug");
  }
  return Bits(b);
}

auto ConstraintProblem::Truth(std::int64_t term) -> CircuitLiteral {
  return circuit_.ReduceOr(Bits(term));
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

auto ConstraintProblem::AddVariable(
    const ErasedReference& lent, std::optional<RandomPart> part,
    const void* value, const value::ValueType& type, bool random,
    ConstraintCycle* cycle, const value::Enumeration* members) -> std::int64_t {
  CircuitBits bits;
  std::vector<std::uint32_t> inputs;
  if (random) {
    for (std::uint64_t i = 0; i < WidthOf(type); ++i) {
      const CircuitLiteral input = circuit_.Input();
      bits.push_back(input);
      inputs.push_back(circuit_.InputIndex(input.Node()));
    }
  } else {
    bits = ConstraintCircuit::Constant(BitsOf(value, type));
  }
  // A chosen variable of an enumerated type takes one of the values the
  // enumeration names, whatever else its type could hold (LRM 18.5).
  std::optional<std::vector<std::optional<std::vector<bool>>>> named;
  if (random && members != nullptr) {
    named = MemberBits(*members);
    CircuitLiteral any = kFalseLiteral;
    for (const std::optional<std::vector<bool>>& member : *named) {
      if (member.has_value()) {
        any = circuit_.Or(
            any, circuit_.Equal(bits, ConstraintCircuit::Constant(*member)));
      }
    }
    hard_.push_back(Hard{.asks = {.condition = any}, .from_program = false});
  }
  const auto term = static_cast<std::uint32_t>(Make(std::move(bits)));
  variable_at_.emplace(lent.storage, variables_.size());
  variables_.push_back(
      Variable{
          .lent = lent,
          .type = &type,
          .term = term,
          .inputs = std::move(inputs),
          .random = random,
          .cycle = random ? cycle : nullptr,
          .members = std::move(named),
          .size_of = std::nullopt,
          .chosen = std::nullopt,
          .part = std::move(part)});
  return term;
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

void ConstraintProblem::HoldWhatIsNotChosen() {
  for (const Variable& variable : variables_) {
    if (!variable.chosen.has_value()) {
      continue;
    }
    const std::vector<bool> now = BitsOf(variable.lent.storage, *variable.type);
    auto& bits = std::get<CircuitBits>(terms_[variable.term]);
    for (std::size_t at = 0; at < bits.size(); ++at) {
      if ((*variable.chosen)[at]) {
        continue;
      }
      // Its input keeps the bit's value, and every constraint reads the bit
      // as the constant it holds, as it reads a variable held whole: what a
      // held bit decides is settled before the answer is.
      hard_.push_back(
          Hard{
              .asks = {.condition = now[at] ? bits[at] : bits[at].Negated()},
              .from_program = false});
      bits[at] = now[at] ? kTrueLiteral : kFalseLiteral;
    }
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
  const auto choose = [&](Variable& variable) {
    if (!chosen) {
      return;
    }
    if (!chosen_bits.has_value()) {
      variable.chosen = std::nullopt;
      return;
    }
    if (!variable.chosen.has_value()) {
      return;
    }
    for (std::uint64_t at = chosen_bits->lsb;
         at < chosen_bits->lsb + chosen_bits->width &&
         at < variable.chosen->size();
         ++at) {
      (*variable.chosen)[at] = true;
    }
  };
  if (const auto it = variable_at_.find(lent.storage);
      it != variable_at_.end()) {
    choose(variables_[it->second]);
    return;
  }
  const std::size_t index = variables_.size();
  // A variable a step holds is held from then on.
  AddVariable(
      lent, part, value, type, chosen && !held_.contains(part), cycle, members);
  if (chosen_bits.has_value()) {
    variables_[index].chosen = std::vector<bool>(WidthOf(type), false);
  }
  choose(variables_[index]);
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
constexpr std::size_t kSizeWidth = 32;
constexpr std::int64_t kSizeEnd = std::int64_t{1} << (kSizeWidth - 1);

auto SizeBits(std::uint64_t count) -> std::vector<bool> {
  std::vector<bool> bits(kSizeWidth);
  for (std::size_t i = 0; i < kSizeWidth; ++i) {
    bits[i] = ((count >> i) & 1U) != 0;
  }
  return bits;
}

}  // namespace

auto ConstraintProblem::ArraySize(
    const ErasedReference& whole, std::size_t count) -> std::int64_t {
  const auto it = array_at_.find(whole.storage);
  if (it == array_at_.end() || !arrays_[it->second].enabled) {
    return Make(ConstraintCircuit::Constant(SizeBits(count)));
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
  CircuitBits bits;
  std::vector<std::uint32_t> inputs;
  for (std::size_t i = 0; i < kSizeWidth; ++i) {
    const CircuitLiteral input = circuit_.Input();
    bits.push_back(input);
    inputs.push_back(circuit_.InputIndex(input.Node()));
  }
  // What every size meets: it is never negative (LRM 7.5.2), and a bounded
  // queue holds no more elements than its declaration allows (LRM 7.10.5).
  hard_.push_back(
      Hard{
          .asks = {.condition = bits.back().Negated()}, .from_program = false});
  if (array.resize.max_size < kSizeEnd) {
    hard_.push_back(
        Hard{
            .asks =
                {.condition = circuit_
                                  .Less(
                                      ConstraintCircuit::Constant(SizeBits(
                                          static_cast<std::uint64_t>(
                                              array.resize.max_size))),
                                      bits, false)
                                  .Negated()},
            .from_program = false});
  }
  const auto term = static_cast<std::uint32_t>(Make(std::move(bits)));
  array.size = variables_.size();
  variables_.push_back(
      Variable{
          .lent = whole,
          .type = nullptr,
          .term = term,
          .inputs = std::move(inputs),
          .random = true,
          .cycle = nullptr,
          .members = std::nullopt,
          .size_of = a,
          .chosen = std::nullopt,
          .part = array.part});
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

auto ConstraintProblem::Defined(CircuitLiteral condition) -> std::int64_t {
  const CircuitLiteral bit = circuit_.Input();
  defined_.push_back(
      DefinedBit{
          .input = circuit_.InputIndex(bit.Node()),
          .settled_by = circuit_.Support(CircuitBits{condition})});
  hard_.push_back(
      Hard{
          .asks =
              {.condition =
                   circuit_.Equal(CircuitBits{bit}, CircuitBits{condition})},
          .from_program = false});
  return Make(CircuitBits{bit});
}

// A size is never negative and below 2^31 (LRM 7.5.2), so a position outside
// that is held by no size.
auto ConstraintProblem::Holds(
    const ErasedReference& array, std::int64_t position) -> std::int64_t {
  if (!SizeOpen(array)) {
    return Make(CircuitBits{kTrueLiteral});
  }
  const std::size_t at = array_at_.at(array.storage);
  auto& positions = holds_[at];
  if (const auto it = positions.find(position); it != positions.end()) {
    return it->second;
  }
  const CircuitBits& size = Bits(variables_.at(*arrays_[at].size).term);
  if (position < 0 || position >= kSizeEnd) {
    return Make(CircuitBits{kFalseLiteral});
  }
  const std::int64_t holds = Defined(circuit_.Less(
      ConstraintCircuit::Constant(
          SizeBits(static_cast<std::uint64_t>(position))),
      size, false));
  positions.emplace(position, holds);
  return holds;
}

auto ConstraintProblem::PastStorage(const ErasedReference& array)
    -> std::int64_t {
  if (!SizeOpen(array)) {
    return Make(CircuitBits{kFalseLiteral});
  }
  RandomArray& open = arrays_.at(array_at_.at(array.storage));
  open.read_past_storage = true;
  return Holds(array, static_cast<std::int64_t>(open.resize.count()));
}

auto ConstraintProblem::Unknown(std::int64_t like) -> std::int64_t {
  if (const auto pending = Unevaluated({like})) {
    return *pending;
  }
  CircuitBits bits;
  for (std::size_t i = 0; i < Bits(like).size(); ++i) {
    bits.push_back(circuit_.Input());
  }
  return Make(std::move(bits));
}

void ConstraintProblem::Iterate(const ErasedReference& array) {
  arrays_.at(array_at_.at(array.storage)).iterated = true;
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

auto ConstraintProblem::AsAssumed(std::int64_t term) const -> std::int64_t {
  const auto it = std::ranges::find_if(assumed_, [&](const Assumption& known) {
    return std::ranges::equal(Bits(known.term), Bits(term));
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
  circuit_ = ConstraintCircuit{};
  terms_.clear();
  variables_.clear();
  variable_at_.clear();
  members_.clear();
  hard_.clear();
  soft_.clear();
  primaries_.clear();
  order_.clear();
  unplaced_.reset();
  distributions_.clear();
  unique_.clear();
  arrays_.clear();
  array_at_.clear();
  chosen_elements_.clear();
  iterating_.clear();
  assumed_.clear();
  holds_.clear();
  defined_.clear();
  computations_.clear();
  pending_.clear();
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
  return AwaitedValue(
      computations_.at(static_cast<std::size_t>(computation)), width, false);
}

auto ConstraintProblem::Known(std::int64_t term) const -> bool {
  return std::holds_alternative<CircuitBits>(Stated(term)) &&
         AwaitedBy(term).empty();
}

auto ConstraintProblem::UnnamedPart(std::int64_t why, std::int64_t width)
    -> std::int64_t {
  if (std::holds_alternative<EvaluationError>(Stated(why))) {
    return why;
  }
  std::unordered_set<std::size_t> awaits = AwaitedBy(why);
  if (awaits.empty()) {
    throw InternalError(
        "ConstraintProblem: a name waits for a value that is known -- please "
        "report this as a bug");
  }
  return AwaitedValue(std::move(awaits), width, true);
}

namespace {

// Whether `support`, in increasing order, holds an input of `inputs`, which
// were made together and so are consecutive.
auto ReadsAny(
    std::span<const std::uint32_t> support,
    std::span<const std::uint32_t> inputs) -> bool {
  if (inputs.empty()) {
    return false;
  }
  const auto at = std::ranges::lower_bound(support, inputs.front());
  return at != support.end() && *at <= inputs.back();
}

}  // namespace

auto ConstraintProblem::RandomVariablesRead(std::int64_t term) const
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> read;
  if (const auto* bits = std::get_if<CircuitBits>(&Stated(term))) {
    std::vector<std::uint32_t> support = circuit_.Support(*bits);
    std::vector<std::uint32_t> settling;
    for (const DefinedBit& defined : defined_) {
      if (std::ranges::binary_search(support, defined.input)) {
        std::ranges::copy(defined.settled_by, std::back_inserter(settling));
      }
    }
    support.insert(support.end(), settling.begin(), settling.end());
    std::ranges::sort(support);
    for (std::size_t v = 0; v < variables_.size(); ++v) {
      if (ReadsAny(support, variables_[v].inputs)) {
        read.insert(v);
      }
    }
  }
  return read;
}

auto ConstraintProblem::AwaitedBy(std::int64_t term) const
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  if (const auto* bits = std::get_if<CircuitBits>(&Stated(term))) {
    const std::vector<std::uint32_t> support = circuit_.Support(*bits);
    for (const PendingValue& value : pending_) {
      if (ReadsAny(support, value.inputs)) {
        awaited.insert(value.awaits.begin(), value.awaits.end());
      }
    }
  }
  return awaited;
}

auto ConstraintProblem::AwaitedValue(
    std::unordered_set<std::size_t> awaits, std::int64_t width, bool unnamed)
    -> std::int64_t {
  CircuitBits bits;
  std::vector<std::uint32_t> inputs;
  for (std::int64_t i = 0; i < width; ++i) {
    const CircuitLiteral input = circuit_.Input();
    bits.push_back(input);
    inputs.push_back(circuit_.InputIndex(input.Node()));
  }
  pending_.push_back(
      PendingValue{
          .inputs = std::move(inputs),
          .awaits = std::move(awaits),
          .unnamed = unnamed});
  return Make(std::move(bits));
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
  std::span<const std::uint32_t> from;
  std::span<const std::uint32_t> to;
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
      for (const std::uint32_t input : raise.from) {
        least = std::max(least.value_or(0), at[input] + raise.by);
      }
      for (const std::uint32_t input : raise.to) {
        if (least.has_value() && at[input] < *least) {
          at[input] = *least;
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

// The inputs of a circuit parted into classes, each named by one input of it,
// its leader. Every input starts alone in its own.
class InputClasses {
 public:
  explicit InputClasses(std::size_t inputs) : toward_(inputs) {
    std::ranges::iota(toward_, std::uint32_t{0});
  }

  // Makes one class of those `inputs` are in.
  void Join(std::span<const std::uint32_t> inputs) {
    if (inputs.empty()) {
      return;
    }
    const std::uint32_t leader = Leader(inputs.front());
    for (const std::uint32_t input : inputs.subspan(1)) {
      toward_[Leader(input)] = leader;
    }
  }

  // The leader of the class `input` is in, found by a path halved on the way.
  auto Leader(std::uint32_t input) -> std::uint32_t {
    while (toward_[input] != input) {
      toward_[input] = toward_[toward_[input]];
      input = toward_[input];
    }
    return input;
  }

 private:
  std::vector<std::uint32_t> toward_;
};

}  // namespace

void ConstraintProblem::Fail(const EvaluationError& error) {
  if (failed_) {
    return;
  }
  failed_ = true;
  runtime_->Diagnostic().ReportAt(error.at, Severity::kError, error.message);
}

auto ConstraintProblem::BitsLeftOpen() const -> std::uint64_t {
  std::uint64_t open = 0;
  for (const Variable& variable : variables_) {
    for (std::size_t bit = 0; bit < variable.inputs.size(); ++bit) {
      if (!variable.chosen.has_value() || (*variable.chosen)[bit]) {
        ++open;
      }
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
  // the iterated sizes where a constraint reads it, and kept otherwise, once
  // no part of the description still to be stated could read it.
  for (RandomArray& array : arrays_) {
    if (array.joins_later && array.size.has_value()) {
      array.iterated = true;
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
    if (!ChooseAwaited()) {
      failed_ = true;
      return false;
    }
    return taken(true);
  }
  if (error.has_value()) {
    Fail(*error);
    return false;
  }
  RestartChangedCycles();
  if (!Solve()) {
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
    if (array.iterated && array.size.has_value()) {
      awaited.insert(*array.size);
    }
  }
  return awaited;
}

auto ConstraintProblem::AwaitedByTheUnstated() const
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  for (const PendingValue& value : pending_) {
    if (value.unnamed) {
      awaited.insert(value.awaits.begin(), value.awaits.end());
    }
  }
  for (const RandomArray& array : arrays_) {
    if (array.iterated && array.size.has_value()) {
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

auto ConstraintProblem::InputsRead(const Constraint& constraint) const
    -> std::vector<std::uint32_t> {
  CircuitBits roots{constraint.condition};
  if (constraint.weighing.has_value()) {
    const CircuitBits& subject =
        Bits(distributions_[constraint.weighing->distribution].subject);
    const CircuitBits read = ReadToWeigh(*constraint.weighing);
    roots.insert(roots.end(), subject.begin(), subject.end());
    roots.insert(roots.end(), read.begin(), read.end());
  }
  return circuit_.Support(roots);
}

auto ConstraintProblem::EveryInputRead() -> ConstraintInputs {
  ConstraintInputs read;
  for (const Hard& hard : hard_) {
    read.hard.push_back(InputsRead(hard.asks));
  }
  for (const Soft& soft : soft_) {
    read.soft.push_back(InputsRead(Asked(soft)));
  }
  return read;
}

auto ConstraintProblem::ChooseAwaited() -> bool {
  const ConstraintInputs read = EveryInputRead();
  const std::vector<Precedence> precedences = Precedences(read);
  const std::vector<std::size_t> depth = Depths(precedences);
  // A constraint reading a value not yet known, or a variable chosen a step
  // later, is split off from this step (LRM 18.5.11); every other one is
  // solved, so what is held here leaves the rest an answer wherever one is
  // left at all.
  std::vector<bool> later(circuit_.InputCount(), false);
  for (const PendingValue& value : pending_) {
    for (const std::uint32_t input : value.inputs) {
      later[input] = true;
    }
  }
  for (std::uint32_t input = 0; input < depth.size(); ++input) {
    if (depth[input] > 0) {
      later[input] = true;
    }
  }
  const auto now =
      [&](const std::vector<std::vector<std::uint32_t>>& constraints) {
        std::vector<bool> solved;
        for (const std::vector<std::uint32_t>& inputs : constraints) {
          solved.push_back(
              std::ranges::none_of(
                  inputs, [&](std::uint32_t input) { return later[input]; }));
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
  const std::vector<std::uint32_t> group = Groups();
  const std::vector<std::size_t> height = Heights();
  const std::unordered_set<std::size_t> awaited = Awaited();
  // While a part of the description is not stated, which any variable may turn
  // out to stand in, only what it waits for is held, and what an order puts
  // before that.
  const std::unordered_set<std::size_t> unstated = AwaitedByTheUnstated();
  std::vector<bool> needed(circuit_.InputCount(), false);
  const auto is_needed = [&](std::uint32_t input) { return needed[input]; };
  for (const std::size_t v : unstated) {
    for (const std::uint32_t input : variables_[v].inputs) {
      needed[input] = true;
    }
  }
  for (bool grew = true; grew;) {
    grew = false;
    for (const Precedence& each : precedences) {
      if (std::ranges::any_of(each.after, is_needed) &&
          !std::ranges::all_of(each.first, is_needed)) {
        for (const std::uint32_t input : each.first) {
          needed[input] = true;
        }
        grew = true;
      }
    }
  }
  const auto may_hold = [&](std::size_t v) {
    const std::vector<std::uint32_t>& inputs = variables_[v].inputs;
    return std::ranges::all_of(
               inputs,
               [&](std::uint32_t input) { return depth[input] == 0; }) &&
           (unstated.empty() || std::ranges::any_of(inputs, is_needed));
  };
  // What the rest waits for is held where nothing it waits for comes first,
  // and with it whatever is chosen before it: a `randc` variable (LRM 18.4.2),
  // and one in a set before the lowest it is chosen in (LRM 18.5.9). What
  // shares a set with it is chosen again once it is held, since only it is a
  // state variable to what waits (LRM 18.5.7.1, 18.5.11).
  std::unordered_map<std::uint32_t, std::size_t> lowest;
  std::vector<std::size_t> held;
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (!awaited.contains(v) || !may_hold(v)) {
      continue;
    }
    held.push_back(v);
    for (const std::uint32_t input : variables_[v].inputs) {
      const auto [at, fresh] = lowest.try_emplace(group[input], height[input]);
      if (!fresh) {
        at->second = std::min(at->second, height[input]);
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
    if (!variable.random || awaited.contains(v) || !may_hold(v)) {
      continue;
    }
    if (std::ranges::any_of(variable.inputs, [&](std::uint32_t input) {
          const auto at = lowest.find(group[input]);
          return at != lowest.end() &&
                 (variable.cycle != nullptr || height[input] > at->second);
        })) {
      held.push_back(v);
    }
  }
  Hold(held);
  return true;
}

auto ConstraintProblem::TiedToPending() const -> std::vector<bool> {
  InputClasses classes(circuit_.InputCount());
  for (const Hard& hard : hard_) {
    classes.Join(InputsRead(hard.asks));
  }
  for (const Variable& variable : variables_) {
    classes.Join(variable.inputs);
  }
  std::unordered_set<std::uint32_t> pending;
  for (const PendingValue& value : pending_) {
    for (const std::uint32_t input : value.inputs) {
      pending.insert(classes.Leader(input));
    }
  }
  std::vector<bool> tied(circuit_.InputCount());
  for (std::uint32_t input = 0; input < tied.size(); ++input) {
    tied[input] = pending.contains(classes.Leader(input));
  }
  return tied;
}

auto ConstraintProblem::Grow() -> bool {
  if (std::ranges::none_of(arrays_, &RandomArray::read_past_storage)) {
    return false;
  }
  ConstraintSat hard(circuit_);
  for (const Hard& each : hard_) {
    hard.Require(each.asks.condition);
  }
  // A size a value not known yet bears on has no largest to grow to until that
  // value is known, and a name whose part is not known may name any size.
  const std::vector<bool> tied = TiedToPending();
  const bool any_may_be_named =
      std::ranges::any_of(pending_, &PendingValue::unnamed);
  std::vector<std::pair<std::size_t, std::uint64_t>> grown;
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    const RandomArray& array = arrays_[a];
    if (!array.read_past_storage || any_may_be_named ||
        std::ranges::any_of(
            variables_[*array.size].inputs,
            [&](std::uint32_t input) { return tied[input]; })) {
      continue;
    }
    const CircuitBits& size = Bits(variables_[*array.size].term);
    const auto may_hold = [&](std::uint64_t count) {
      return hard.Satisfiable(
          std::array{
              circuit_
                  .Less(
                      size, ConstraintCircuit::Constant(SizeBits(count)), false)
                  .Negated()});
    };
    const std::uint64_t now = array.resize.count();
    if (!may_hold(now + 1)) {
      continue;
    }
    // The largest size the hard constraints allow, which the array is grown
    // to: the answer's size is at most that, and every position below it is
    // then an element the constraints read.
    std::uint64_t low = now + 1;
    std::uint64_t high = kSizeEnd - 1;
    while (low < high) {
      const std::uint64_t middle = low + ((high - low + 1) / 2);
      if (may_hold(middle)) {
        low = middle;
      } else {
        high = middle - 1;
      }
    }
    SnapshotOutermost(a);
    grown.emplace_back(a, low);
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

auto ConstraintProblem::HeldInputs(std::size_t array) const
    -> std::vector<std::uint32_t> {
  std::vector<std::uint32_t> inputs;
  const auto take = [&](std::size_t v) {
    if (variables_[v].random) {
      std::ranges::copy(variables_[v].inputs, std::back_inserter(inputs));
    }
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
  return inputs;
}

void ConstraintProblem::PinSizesTheAnswerDrops() {
  for (const RandomArray& array : arrays_) {
    if (!array.size.has_value() || !variables_[*array.size].random) {
      continue;
    }
    std::optional<CircuitLiteral> held;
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
      const CircuitLiteral holds =
          Truth(Holds(outer.whole, static_cast<std::int64_t>(position)));
      held = held.has_value() ? circuit_.And(*held, holds) : holds;
    }
    if (!held.has_value()) {
      continue;
    }
    const Variable& size = variables_[*array.size];
    const std::uint64_t length = array.resize.count();
    std::vector<bool> bits(size.inputs.size());
    for (std::size_t i = 0; i < bits.size(); ++i) {
      bits[i] = ((length >> i) & 1U) != 0;
    }
    hard_.push_back(
        Hard{
            .asks = {.condition = circuit_.Or(*held, Pin(size, bits))},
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
    if (count > runtime_->Randomize().NodeBudget()) {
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
    if (variables_[v].random) {
      held.push_back(v);
    }
  }
  Hold(held);
  return true;
}

auto ConstraintProblem::DrawnBits(const Variable& variable) const
    -> std::vector<bool> {
  std::vector<bool> bits(variable.inputs.size());
  for (std::size_t i = 0; i < bits.size(); ++i) {
    bits[i] = answer_[variable.inputs[i]];
  }
  return bits;
}

auto ConstraintProblem::DrawnCount(const Variable& variable) const
    -> std::size_t {
  std::size_t count = 0;
  const std::vector<bool> bits = DrawnBits(variable);
  for (std::size_t i = 0; i < bits.size(); ++i) {
    if (bits[i]) {
      count |= std::size_t{1} << i;
    }
  }
  return count;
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
           before = BitsOf(variable.lent.storage, *variable.type)] {
            WriteBits(lent, *type, before);
          });
    }
    WriteBits(
        variable.lent, *variable.type, DrawnBits(variable), variable.chosen);
    if (variable.part.has_value()) {
      held_.insert(*variable.part);
    }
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
    held_.insert(arrays_[*variable.size_of].part);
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
}

auto ConstraintProblem::Named(
    const ErasedReference& lent, const void* value,
    const value::ValueType& type) -> std::int64_t {
  if (const auto it = variable_at_.find(lent.storage);
      it != variable_at_.end()) {
    return variables_[it->second].term;
  }
  return AddVariable(
      lent, std::nullopt, value, type, false, nullptr, MembersOf(lent));
}

auto ConstraintProblem::Constant(
    const void* value, const value::ValueType& type) -> std::int64_t {
  return Make(ConstraintCircuit::Constant(BitsOf(value, type)));
}

auto ConstraintProblem::NoObject(base::SourceLocation at) -> std::int64_t {
  return Make(
      EvaluationError{
          .message = base::DiagMessage(
              "a constraint reaches through a null object handle"),
          .at = at});
}

auto ConstraintProblem::NoElement(base::SourceLocation at) -> std::int64_t {
  return Make(
      EvaluationError{
          .message = base::DiagMessage(
              "a constraint reads an element its random array does not hold"),
          .at = at});
}

auto ConstraintProblem::WrongTag(base::SourceLocation at) -> std::int64_t {
  return Make(
      EvaluationError{
          .message = base::DiagMessage(
              "a constraint reads a member of a tagged union its tag does not "
              "name"),
          .at = at});
}

auto ConstraintProblem::Negate(std::int64_t a) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  return Make(circuit_.Neg(Bits(a)));
}

auto ConstraintProblem::BitwiseNot(std::int64_t a) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  return Make(ConstraintCircuit::Not(Bits(a)));
}

auto ConstraintProblem::ReduceAnd(std::int64_t a) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  return Make(CircuitBits{circuit_.ReduceAnd(Bits(a))});
}

auto ConstraintProblem::ReduceOr(std::int64_t a) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  return Make(CircuitBits{circuit_.ReduceOr(Bits(a))});
}

auto ConstraintProblem::ReduceXor(std::int64_t a) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  return Make(CircuitBits{circuit_.ReduceXor(Bits(a))});
}

auto ConstraintProblem::LogicalNot(std::int64_t a) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  return Make(CircuitBits{Truth(a).Negated()});
}

auto ConstraintProblem::Add(std::int64_t a, std::int64_t b) -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.Add(Bits(a), SameWidth(a, b)));
}

auto ConstraintProblem::Subtract(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.Sub(Bits(a), SameWidth(a, b)));
}

auto ConstraintProblem::Multiply(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.Mul(Bits(a), SameWidth(a, b)));
}

auto ConstraintProblem::Divide(std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.Div(Bits(a), SameWidth(a, b), is_signed));
}

auto ConstraintProblem::Remainder(
    std::int64_t a, std::int64_t b, bool is_signed) -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.Rem(Bits(a), SameWidth(a, b), is_signed));
}

auto ConstraintProblem::BitwiseAnd(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.And(Bits(a), SameWidth(a, b)));
}

auto ConstraintProblem::BitwiseOr(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.Or(Bits(a), SameWidth(a, b)));
}

auto ConstraintProblem::BitwiseXor(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(circuit_.Xor(Bits(a), SameWidth(a, b)));
}

auto ConstraintProblem::ShiftLeft(std::int64_t a, std::int64_t amount)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, amount})) {
    return *pending;
  }
  return Make(circuit_.ShiftLeft(Bits(a), Bits(amount)));
}

auto ConstraintProblem::ShiftRight(
    std::int64_t a, std::int64_t amount, bool arithmetic) -> std::int64_t {
  if (const auto pending = Unevaluated({a, amount})) {
    return *pending;
  }
  return Make(circuit_.ShiftRight(Bits(a), Bits(amount), arithmetic));
}

auto ConstraintProblem::Equal(std::int64_t a, std::int64_t b) -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  const std::int64_t left = AsAssumed(a);
  const std::int64_t right = AsAssumed(b);
  return Make(CircuitBits{circuit_.Equal(Bits(left), SameWidth(left, right))});
}

auto ConstraintProblem::Less(std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(CircuitBits{circuit_.Less(Bits(a), SameWidth(a, b), is_signed)});
}

// An operand that is false decides `&&`, and one that is true decides `||`,
// whatever the other would give, an evaluation error included; otherwise an
// operand with no value is what the operation gives (LRM 18.5.12, Figure
// 18-3).
auto ConstraintProblem::LogicalAnd(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (HeldFalse(a) || HeldFalse(b)) {
    return Make(CircuitBits{kFalseLiteral});
  }
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(CircuitBits{circuit_.And(Truth(a), Truth(b))});
}

auto ConstraintProblem::LogicalOr(std::int64_t a, std::int64_t b)
    -> std::int64_t {
  if (HeldTrue(a) || HeldTrue(b)) {
    return Make(CircuitBits{kTrueLiteral});
  }
  if (const auto pending = Unevaluated({a, b})) {
    return *pending;
  }
  return Make(CircuitBits{circuit_.Or(Truth(a), Truth(b))});
}

auto ConstraintProblem::Concatenate(std::int64_t high, std::int64_t low)
    -> std::int64_t {
  if (const auto pending = Unevaluated({high, low})) {
    return *pending;
  }
  CircuitBits bits = Bits(low);
  const CircuitBits& upper = Bits(high);
  bits.insert(bits.end(), upper.begin(), upper.end());
  return Make(std::move(bits));
}

// A condition that is held decides which operand the select gives, as a
// guard's does (LRM 11.4.11, 18.5.12).
auto ConstraintProblem::Select(
    std::int64_t condition, std::int64_t then_term, std::int64_t else_term)
    -> std::int64_t {
  if (const auto pending = Unevaluated({condition})) {
    return *pending;
  }
  if (HeldTrue(condition)) {
    return then_term;
  }
  if (HeldFalse(condition)) {
    return else_term;
  }
  if (const auto pending = Unevaluated({then_term, else_term})) {
    return *pending;
  }
  return Make(circuit_.Select(
      Truth(condition), Bits(then_term), SameWidth(then_term, else_term)));
}

auto ConstraintProblem::Resize(
    std::int64_t a, std::int64_t width, bool sign_extend) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  return Make(
      ConstraintCircuit::Resize(
          Bits(a), static_cast<std::size_t>(width), sign_extend));
}

auto ConstraintProblem::Slice(
    std::int64_t a, std::int64_t offset, std::int64_t width) -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  const CircuitBits& bits = Bits(a);
  CircuitBits out;
  for (std::int64_t i = 0; i < width; ++i) {
    const auto at = static_cast<std::size_t>(offset + i);
    out.push_back(at < bits.size() ? bits[at] : kFalseLiteral);
  }
  return Make(std::move(out));
}

// The block at bit 0 comes out most significant, so the blocks are laid from
// the top down in the order they are cut.
auto ConstraintProblem::ReverseBlocks(std::int64_t a, std::int64_t block)
    -> std::int64_t {
  if (const auto pending = Unevaluated({a})) {
    return *pending;
  }
  const CircuitBits& bits = Bits(a);
  const auto size = static_cast<std::size_t>(block);
  CircuitBits out(bits.size());
  std::size_t top = bits.size();
  for (std::size_t start = 0; start < bits.size(); start += size) {
    const std::size_t count = std::min(size, bits.size() - start);
    top -= count;
    std::copy_n(
        bits.begin() + static_cast<std::ptrdiff_t>(start), count,
        out.begin() + static_cast<std::ptrdiff_t>(top));
  }
  return Make(std::move(out));
}

auto ConstraintProblem::Admits(std::int64_t guard) -> bool {
  if (const auto pending = Unevaluated({guard})) {
    Unstated(*pending);
    return false;
  }
  return !HeldFalse(guard);
}

auto ConstraintProblem::HeldAs(std::int64_t term, bool truth) -> bool {
  return truth ? HeldTrue(term) : HeldFalse(term);
}

auto ConstraintProblem::Unselected(std::int64_t condition, bool truth) -> bool {
  return !std::holds_alternative<CircuitBits>(Stated(condition)) ||
         HeldAs(condition, !truth);
}

void ConstraintProblem::Require(std::int64_t condition) {
  if (const auto pending = Unevaluated({condition})) {
    Unstated(*pending);
    return;
  }
  hard_.push_back(
      Hard{.asks = {.condition = Truth(condition)}, .from_program = true});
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
  const auto* bits = std::get_if<CircuitBits>(&Stated(term));
  return bits == nullptr || std::ranges::any_of(*bits, [](CircuitLiteral bit) {
           return !bit.IsConstant();
         });
}

auto ConstraintProblem::HeldValue(std::int64_t term) const -> std::int64_t {
  const CircuitBits& bits = Bits(term);
  std::uint64_t value = 0;
  for (std::size_t i = 0; i < bits.size() && i < 64; ++i) {
    if (!bits[i].IsConstant()) {
      throw InternalError(
          "ConstraintProblem: the value of a term the call chooses is asked "
          "for -- please report this as a bug");
    }
    if (bits[i] == kTrueLiteral) {
      value |= std::uint64_t{1} << i;
    }
  }
  return static_cast<std::int64_t>(value);
}

auto ConstraintProblem::PrimaryPlacedBy(std::int64_t position) -> std::int64_t {
  placing_.merge(RandomVariablesRead(position));
  // A position reading nothing but sizes is fixed once they are, which are
  // chosen before the elements they hold (LRM 18.4), so they wait to be
  // chosen and the description is stated again with them held.
  const std::vector<std::uint32_t> support = circuit_.Support(Bits(position));
  std::vector<RandomArray*> sized;
  std::size_t covered = 0;
  for (RandomArray& array : arrays_) {
    if (!array.size.has_value()) {
      continue;
    }
    const auto read = static_cast<std::size_t>(std::ranges::count_if(
        variables_[*array.size].inputs, [&](std::uint32_t input) {
          return std::ranges::binary_search(support, input);
        }));
    if (read != 0) {
      sized.push_back(&array);
      covered += read;
    }
  }
  if (!sized.empty() && covered == support.size()) {
    for (RandomArray* array : sized) {
      array->iterated = true;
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

auto ConstraintProblem::InputsOf(const ConstraintPrimary& primary) const
    -> std::vector<std::uint32_t> {
  return std::visit(
      Overloaded{
          [&](const BitsOfStorage& s) -> std::vector<std::uint32_t> {
            const auto it = variable_at_.find(s.storage);
            if (it == variable_at_.end() || !variables_[it->second].random) {
              return {};
            }
            const std::vector<std::uint32_t>& all =
                variables_[it->second].inputs;
            const std::uint64_t first = std::min<std::uint64_t>(
                s.bits.lsb, static_cast<std::uint64_t>(all.size()));
            const std::uint64_t end = std::min<std::uint64_t>(
                s.bits.lsb + s.bits.width,
                static_cast<std::uint64_t>(all.size()));
            return {
                all.begin() + static_cast<std::ptrdiff_t>(first),
                all.begin() + static_cast<std::ptrdiff_t>(end)};
          },
          [&](const SizeOfArray& s) -> std::vector<std::uint32_t> {
            const auto it = array_at_.find(s.array);
            if (it == array_at_.end() ||
                !arrays_[it->second].size.has_value()) {
              return {};
            }
            return variables_[*arrays_[it->second].size].inputs;
          },
          [&](const ElementsOfArray& s) -> std::vector<std::uint32_t> {
            const auto it = array_at_.find(s.array);
            if (it == array_at_.end()) {
              return {};
            }
            return HeldInputs(it->second);
          },
          [](const EveryPartOfVariable&) -> std::vector<std::uint32_t> {
            throw InternalError(
                "ConstraintProblem: an ordering names a whole variable that is "
                "not integral -- please report this as a bug");
          },
          [](const PartPlacedByCall&) -> std::vector<std::uint32_t> {
            throw InternalError(
                "ConstraintProblem: an ordering names a part the call places "
                "-- please report this as a bug");
          },
          [](const NoPart&) -> std::vector<std::uint32_t> { return {}; }},
      primary);
}

void ConstraintProblem::Prefer(
    std::int64_t condition, std::span<const std::int64_t> named) {
  if (const auto pending = Unevaluated({condition})) {
    Unstated(*pending);
    return;
  }
  soft_.push_back(
      Soft{
          .asks = {.condition = Truth(condition)},
          .named = PrimariesAt(named)});
}

auto ConstraintProblem::Asked(const Soft& soft) -> Constraint {
  Constraint asked = soft.asks;
  asked.condition = circuit_.Or(asked.condition, soft.dropped);
  if (asked.weighing.has_value()) {
    asked.weighing->guard =
        circuit_.And(asked.weighing->guard, soft.dropped.Negated());
  }
  return asked;
}

void ConstraintProblem::DisableSoft(std::int64_t target, std::int64_t guard) {
  if (Unplaced(target, "disable soft")) {
    return;
  }
  if (const auto pending = Unevaluated({guard})) {
    Unstated(*pending);
    return;
  }
  const ConstraintPrimary& disabled = PrimaryAt(target);
  const CircuitLiteral holds = Truth(guard);
  for (Soft& soft : soft_) {
    if (std::ranges::any_of(soft.named, [&](const ConstraintPrimary& named) {
          return Overlaps(named, disabled);
        })) {
      soft.dropped = circuit_.Or(soft.dropped, holds);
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

auto ConstraintProblem::MemberOf(
    const StatedDistribution& stated, const StatedItem& item)
    -> CircuitLiteral {
  const CircuitBits& subject = Bits(stated.subject);
  return circuit_.And(
      circuit_.Less(subject, Bits(item.low), stated.is_signed).Negated(),
      circuit_.Less(Bits(item.high), subject, stated.is_signed).Negated());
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
  if (const auto pending = Unevaluated(read)) {
    Unstated(*pending);
    return std::nullopt;
  }
  Weighing weighing{
      .distribution = index,
      .guard = Truth(guard),
      .members = {},
      .unnamed = kTrueLiteral};
  CircuitLiteral allowed = kFalseLiteral;
  for (const StatedItem& item : stated.items) {
    const CircuitLiteral member = MemberOf(stated, item);
    weighing.members.push_back(member);
    weighing.unnamed = circuit_.And(weighing.unnamed, member.Negated());
    allowed = circuit_.Or(allowed, circuit_.And(member, Truth(item.weight)));
  }
  if (stated.default_weight.has_value()) {
    allowed = circuit_.Or(
        allowed, circuit_.And(weighing.unnamed, Truth(*stated.default_weight)));
  }
  return Constraint{
      .condition = circuit_.Or(weighing.guard.Negated(), allowed),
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
        Soft{.asks = *std::move(asks), .named = PrimariesAt(named)});
  }
}

auto ConstraintProblem::ReadToWeigh(const Weighing& weighing) const
    -> CircuitBits {
  const StatedDistribution& stated = distributions_[weighing.distribution];
  CircuitBits read{weighing.guard};
  const auto add = [&](std::int64_t term) {
    const CircuitBits& bits = Bits(term);
    read.insert(read.end(), bits.begin(), bits.end());
  };
  for (const StatedItem& item : stated.items) {
    add(item.low);
    add(item.high);
    add(item.weight);
  }
  if (stated.default_weight.has_value()) {
    add(*stated.default_weight);
  }
  return read;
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
  if (const auto pending = Unevaluated(read)) {
    Unstated(*pending);
    return;
  }
  const CircuitLiteral holds = Truth(guard);
  for (std::size_t i = 0; i < members.size(); ++i) {
    for (std::size_t j = i + 1; j < members.size(); ++j) {
      const CircuitLiteral both =
          circuit_.And(Truth(members[i].present), Truth(members[j].present));
      const CircuitLiteral same = circuit_.Equal(
          Bits(members[i].term), SameWidth(members[i].term, members[j].term));
      hard_.push_back(
          Hard{
              .asks =
                  {.condition = circuit_.Or(
                       circuit_.And(holds, both).Negated(), same.Negated())},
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

auto ConstraintProblem::Pin(
    const Variable& variable, const std::vector<bool>& bits) -> CircuitLiteral {
  CircuitLiteral pinned = kTrueLiteral;
  for (std::size_t i = 0; i < variable.inputs.size(); ++i) {
    const CircuitLiteral input =
        CircuitLiteral::Of(circuit_.InputNode(variable.inputs[i]));
    pinned = circuit_.And(pinned, bits[i] ? input : input.Negated());
  }
  return pinned;
}

namespace {

// What the constraints `roots` say of the variable whose input bits are
// `own`, as a number two calls agree on exactly where the constraints are the
// same.
auto ConstraintSignature(
    ConstraintCircuit& circuit, std::span<const CircuitLiteral> roots,
    std::span<const std::uint32_t> own) -> std::size_t {
  CircuitLiteral all = kTrueLiteral;
  for (const CircuitLiteral root : roots) {
    all = circuit.And(all, root);
  }
  return NumberedCondition::Hash{}(
      CanonicalConditionOf(circuit, all, own).condition);
}

}  // namespace

void ConstraintProblem::RestartChangedCycles() {
  // The constraints on a cyclic variable are every hard or soft constraint
  // reading one of its bits.
  for (const Variable& variable : variables_) {
    if (variable.cycle == nullptr ||
        !compared_cycles_.insert(variable.cycle).second) {
      continue;
    }
    const auto reads_it = [&](CircuitLiteral literal) {
      const std::array roots{literal};
      return ReadsAny(circuit_.Support(roots), variable.inputs);
    };
    std::vector<CircuitLiteral> hard_on_it;
    for (const Hard& hard : hard_) {
      if (reads_it(hard.asks.condition)) {
        hard_on_it.push_back(hard.asks.condition);
      }
    }
    std::vector<CircuitLiteral> soft_on_it;
    for (const Soft& soft : soft_) {
      const CircuitLiteral asked = Asked(soft).condition;
      if (reads_it(asked)) {
        soft_on_it.push_back(asked);
      }
    }
    std::size_t signature =
        ConstraintSignature(circuit_, hard_on_it, variable.inputs);
    base::HashCombine(
        signature, ConstraintSignature(circuit_, soft_on_it, variable.inputs));
    variable.cycle->ConstrainedBy(signature, CallGenerator());
  }
}

auto ConstraintProblem::ChooseCycles(CircuitLiteral& condition) -> bool {
  ConstraintSampler sampler(circuit_, runtime_->Randomize().NodeBudget());
  for (const Variable& variable : variables_) {
    ConstraintCycle* cycle = variable.cycle;
    if (cycle == nullptr) {
      continue;
    }
    // The value at a position of the cycle: the member at that position for a
    // variable of an enumerated type, which runs through its members, and the
    // position itself for any other.
    const auto bits_at =
        [&](std::uint64_t position) -> std::optional<std::vector<bool>> {
      if (variable.members.has_value()) {
        return (*variable.members)[position];
      }
      std::vector<bool> bits(variable.inputs.size());
      for (std::size_t i = 0; i < bits.size(); ++i) {
        bits[i] = i < 64 && ((position >> i) & 1U) != 0;
      }
      return bits;
    };
    const auto position_of =
        [&](const std::vector<bool>& bits) -> std::uint64_t {
      if (variable.members.has_value()) {
        const auto at = std::ranges::find(*variable.members, bits);
        return static_cast<std::uint64_t>(at - variable.members->begin());
      }
      std::uint64_t position = 0;
      for (std::size_t i = 0; i < bits.size() && i < 64; ++i) {
        position |= std::uint64_t{bits[i] ? 1U : 0U} << i;
      }
      return position;
    };
    const std::array roots{condition};
    const std::vector<std::uint32_t> support = circuit_.Support(roots);
    const bool constrained =
        std::ranges::any_of(variable.inputs, [&](std::uint32_t input) {
          return std::ranges::binary_search(support, input);
        });
    // A variable no constraint reaches takes the permutation's next position.
    // One a constraint reaches takes a position drawn uniformly among those
    // the constraints allow and this permutation has not yet taken, which is a
    // random permutation of the allowed values (LRM 18.4.2).
    const auto choose = [&]() -> std::optional<std::uint64_t> {
      if (!constrained) {
        return cycle->ValueAt(cycle->Cursor());
      }
      CircuitLiteral untaken = condition;
      for (const std::uint64_t taken : cycle->Taken()) {
        if (const std::optional<std::vector<bool>> bits = bits_at(taken)) {
          untaken = circuit_.And(untaken, Pin(variable, *bits).Negated());
        }
      }
      const std::optional<std::vector<bool>> drawn =
          sampler.Draw(untaken, variable.inputs, CallGenerator());
      if (!drawn.has_value()) {
        return std::nullopt;
      }
      return position_of(*drawn);
    };
    std::optional<std::uint64_t> value = choose();
    if (!value.has_value()) {
      // None left in this permutation meets the constraints, so another is
      // begun (LRM 18.4.2).
      cycle->Restart(CallGenerator());
      value = choose();
    }
    if (!value.has_value()) {
      return false;
    }
    const CircuitLiteral pinned = Pin(variable, *bits_at(*value));
    condition = circuit_.And(condition, pinned);
    hard_.push_back(Hard{.asks = {.condition = pinned}, .from_program = false});
    cycled_.emplace_back(cycle, *value);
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

// What is asked of it only grows, so one solver answers every question of it.
class ConstraintProblem::PartialAnswer {
 public:
  PartialAnswer(ConstraintCircuit& circuit, CircuitLiteral condition)
      : circuit_(&circuit), condition_(condition), sat_(circuit) {
    sat_.Require(condition);
  }

  // Whether some answer to all required so far makes each of `more` true too.
  [[nodiscard]] auto CanHold(std::span<const CircuitLiteral> more) -> bool {
    return sat_.Satisfiable(more);
  }
  [[nodiscard]] auto CanHold(CircuitLiteral more) -> bool {
    return CanHold(std::array{more});
  }
  // What `literal` is where every answer to all required so far gives it one
  // value, which makes it one of the condition's backbone (Janota, Lynce and
  // Marques-Silva, AI Communications 2015).
  [[nodiscard]] auto BackboneValue(CircuitLiteral literal)
      -> std::optional<bool> {
    if (literal.IsConstant()) {
      return literal == kTrueLiteral;
    }
    if (!CanHold(literal)) {
      return false;
    }
    if (!CanHold(literal.Negated())) {
      return true;
    }
    return std::nullopt;
  }
  void Require(CircuitLiteral more) {
    condition_ = circuit_->And(condition_, more);
    sat_.Require(more);
  }
  // Everything required so far.
  [[nodiscard]] auto Condition() const -> CircuitLiteral {
    return condition_;
  }

 private:
  ConstraintCircuit* circuit_;
  CircuitLiteral condition_;
  ConstraintSat sat_;
};

auto ConstraintProblem::Solve() -> bool {
  const base::SourceLocationScope bound(written_at_);
  if (unplaced_.has_value()) {
    throw SimulationError(
        "'{}' names a part of a random variable at a position the call "
        "chooses",
        *unplaced_);
  }
  answer_.assign(circuit_.InputCount(), false);
  cycled_.clear();
  CircuitLiteral everything = kTrueLiteral;
  for (const Hard& hard : hard_) {
    everything = circuit_.And(everything, hard.asks.condition);
  }
  if (!ChooseCycles(everything)) {
    return false;
  }

  const std::vector<std::uint32_t> group = Groups();
  const std::vector<std::size_t> height = Heights();
  // The inputs a constraint the program states reads, a size among them only
  // where its text reads it, as the bit saying a size holds a position is a
  // term of the problem's own.
  std::vector<bool> read_by_program(circuit_.InputCount(), false);
  std::map<std::uint32_t, TiedVariables> tied;
  for (const Hard& hard : hard_) {
    const std::vector<std::uint32_t> read = InputsRead(hard.asks);
    if (hard.from_program) {
      for (const std::uint32_t input : read) {
        read_by_program[input] = true;
      }
    }
    // A constraint reading nothing the call chooses is a check of the values
    // held (LRM 18.11.1).
    if (read.empty()) {
      if (hard.asks.condition == kFalseLiteral) {
        return false;
      }
      continue;
    }
    TiedVariables& at = tied[group[read.front()]];
    at.condition = circuit_.And(at.condition, hard.asks.condition);
    if (hard.asks.weighing.has_value()) {
      at.weighings.push_back(*hard.asks.weighing);
    }
  }
  // A soft constraint stated later outranks one stated earlier (LRM
  // 18.5.13.1).
  for (const Soft& soft : soft_ | std::views::reverse) {
    Constraint asked = Asked(soft);
    const std::vector<std::uint32_t> read = InputsRead(asked);
    if (!read.empty()) {
      tied[group[read.front()]].soft.push_back(std::move(asked));
    }
  }
  for (std::size_t v = 0; v < variables_.size(); ++v) {
    if (variables_[v].random) {
      tied[group[variables_[v].inputs.front()]].variables.push_back(v);
    }
  }
  return std::ranges::all_of(tied, [&](const auto& each) {
    return SolveTied(each.second, height, read_by_program);
  });
}

auto ConstraintProblem::SolveTied(
    const TiedVariables& tied, std::span<const std::size_t> height,
    std::vector<bool>& read_by_program) -> bool {
  PartialAnswer answer(circuit_, tied.condition);
  // The soft constraints are kept where they can be, the first ranked first.
  // One not kept is as though it were never stated (LRM 18.5.13), so it weighs
  // nothing either.
  std::vector<Weighing> weighings = tied.weighings;
  for (const Constraint& soft : tied.soft) {
    if (!answer.CanHold(soft.condition)) {
      continue;
    }
    answer.Require(soft.condition);
    for (const std::uint32_t input : InputsRead(soft)) {
      read_by_program[input] = true;
    }
    if (soft.weighing.has_value()) {
      weighings.push_back(*soft.weighing);
    }
  }
  // Constraints on no variable the call chooses leave only whether they can
  // hold.
  if (tied.variables.empty()) {
    return answer.CanHold(kTrueLiteral);
  }

  // A size no hard constraint of the program reads, and no soft one the
  // answer keeps, keeps the length the array had (LRM 18.4).
  for (const std::size_t v : tied.variables) {
    const Variable& variable = variables_[v];
    if (!variable.size_of.has_value() ||
        std::ranges::any_of(variable.inputs, [&](std::uint32_t input) {
          return read_by_program[input];
        })) {
      continue;
    }
    const std::size_t length =
        length_before_.at(arrays_[*variable.size_of].part);
    std::vector<bool> bits(variable.inputs.size());
    for (std::size_t i = 0; i < bits.size(); ++i) {
      bits[i] = ((static_cast<std::uint64_t>(length) >> i) & 1U) != 0;
    }
    answer.Require(Pin(variable, bits));
  }

  std::ranges::sort(weighings, {}, &Weighing::distribution);
  std::vector<WaitingDistribution> waiting;
  for (const Weighing& weighing : weighings) {
    std::vector<std::uint32_t> subject =
        circuit_.Support(Bits(distributions_[weighing.distribution].subject));
    // A subject the call does not choose has nothing left to weigh.
    if (!subject.empty()) {
      waiting.push_back(
          WaitingDistribution{
              .weighing = weighing,
              .subject = std::move(subject),
              .read = circuit_.Support(ReadToWeigh(weighing)),
              .items = ItemsOf(weighing)});
    }
  }

  // The sets are drawn from the highest bits to those of height zero.
  std::size_t highest = 0;
  for (const std::size_t v : tied.variables) {
    for (const std::uint32_t input : variables_[v].inputs) {
      highest = std::max(highest, height[input]);
    }
  }
  for (std::size_t set = highest + 1; set-- > 0;) {
    std::vector<std::uint32_t> inputs;
    for (const std::size_t v : tied.variables) {
      for (const std::uint32_t input : variables_[v].inputs) {
        if (height[input] == set) {
          inputs.push_back(input);
        }
      }
    }
    // Every distribution of a value complete once this set is drawn weighs it
    // first (LRM 18.5.3).
    std::vector<WaitingDistribution> due;
    std::vector<WaitingDistribution> later;
    for (WaitingDistribution& each : waiting) {
      const bool complete = std::ranges::all_of(
          each.subject,
          [&](std::uint32_t input) { return height[input] >= set; });
      (complete ? due : later).push_back(std::move(each));
    }
    waiting = std::move(later);
    if (!WeighAll(answer, std::move(due), inputs) ||
        !DrawInputs(answer, inputs)) {
      return false;
    }
    // What is drawn holds for the sets drawn after it, and none is after the
    // last.
    if (set == 0) {
      break;
    }
    for (const std::uint32_t input : inputs) {
      const CircuitLiteral bit = CircuitLiteral::Of(circuit_.InputNode(input));
      answer.Require(answer_[input] ? bit : bit.Negated());
    }
  }
  return true;
}

auto ConstraintProblem::WeighAll(
    PartialAnswer& answer, std::vector<WaitingDistribution> due,
    std::span<const std::uint32_t> set) -> bool {
  while (!due.empty()) {
    std::vector<WaitingDistribution> unknown;
    for (WaitingDistribution& each : due) {
      if (auto candidates = Candidates(answer, each.weighing)) {
        Pick(answer, *std::move(candidates));
      } else {
        unknown.push_back(std::move(each));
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
      if (!TakesAnItem(answer, due, at)) {
        first.push_back(at);
      }
    }
    if (first.empty()) {
      first.push_back(0);
    }
    std::vector<std::uint32_t> drawn(set.begin(), set.end());
    for (const std::size_t at : first) {
      drawn.insert(drawn.end(), due[at].read.begin(), due[at].read.end());
    }
    std::ranges::sort(drawn);
    const auto repeated = std::ranges::unique(drawn);
    drawn.erase(repeated.begin(), repeated.end());
    if (!DrawInputs(answer, drawn)) {
      return false;
    }
    const auto hold = [&](const CircuitBits& bits) {
      const std::vector<bool> values = circuit_.Evaluate(bits, answer_);
      for (std::size_t i = 0; i < bits.size(); ++i) {
        answer.Require(values[i] ? bits[i] : bits[i].Negated());
      }
      return values;
    };
    for (const std::size_t at : first) {
      // Numbers that take no item alone can take one beside those just held.
      if (at != first.front() && TakesAnItem(answer, due, at)) {
        continue;
      }
      // The weights of a distribution that is not asked for weigh nothing, so
      // they are left as they are.
      const Weighing& weighing = due[at].weighing;
      if (hold({weighing.guard}).front()) {
        hold(ReadToWeigh(weighing));
      }
    }
  }
  return true;
}

auto ConstraintProblem::TakesAnItem(
    PartialAnswer& answer, std::span<WaitingDistribution> due, std::size_t at)
    -> bool {
  if (due.size() == 1) {
    return false;
  }
  std::size_t most_items = 0;
  for (WaitingDistribution& each : due) {
    // What an answer is held to only grows, so an item gone stays gone.
    std::erase_if(
        each.items, [&](CircuitLiteral item) { return !answer.CanHold(item); });
    most_items = std::max(most_items, each.items.size());
  }
  const std::optional<CircuitBits> ways =
      WaysToSettle(answer, due[at].weighing);
  if (!ways.has_value()) {
    return LeavesFewerValues(answer, due, at);
  }
  return std::ranges::any_of(*ways, [&](CircuitLiteral numbers) {
    std::vector<const WaitingDistribution*> asked;
    for (std::size_t other = 0; other < due.size(); ++other) {
      if (other != at &&
          answer.CanHold(std::array{numbers, due[other].weighing.guard})) {
        asked.push_back(&due[other]);
      }
    }
    for (std::size_t nth = 0; nth < most_items; ++nth) {
      // One answer holding an item of each shows at once that none of
      // these is taken; only where there is none is each asked about.
      CircuitBits together{numbers};
      for (const WaitingDistribution* other : asked) {
        if (nth < other->items.size()) {
          together.push_back(other->items[nth]);
        }
      }
      if (!answer.CanHold(together) &&
          std::ranges::any_of(
              together | std::views::drop(1), [&](CircuitLiteral item) {
                return !answer.CanHold(std::array{numbers, item});
              })) {
        return true;
      }
    }
    return false;
  });
}

auto ConstraintProblem::LeavesFewerValues(
    const PartialAnswer& answer, std::span<const WaitingDistribution> due,
    std::size_t at) -> bool {
  // An input for each bit of the numbers that is none itself, equal to it in
  // every answer, so a count of what these inputs can be is one of what the
  // numbers can come to. Where the distribution is not asked for, its bounds
  // and weights come to one thing.
  const Weighing& weighing = due[at].weighing;
  CircuitLiteral counted = answer.Condition();
  std::vector<std::uint32_t> numbers;
  std::set<std::uint32_t> seen{kFalseLiteral.Node()};
  const auto add = [&](CircuitLiteral bit) {
    if (!seen.insert(bit.Node()).second) {
      return;
    }
    if (circuit_.IsInput(bit.Node())) {
      numbers.push_back(circuit_.InputIndex(bit.Node()));
      return;
    }
    const CircuitLiteral number = circuit_.Input();
    numbers.push_back(circuit_.InputIndex(number.Node()));
    counted = circuit_.And(counted, circuit_.Xor(number, bit).Negated());
  };
  add(weighing.guard);
  for (const CircuitLiteral bit : ReadToWeigh(weighing)) {
    add(circuit_.And(weighing.guard, bit));
  }
  std::ranges::sort(numbers);
  const ConstraintSampler sampler(circuit_, runtime_->Randomize().NodeBudget());
  const auto values_beside = [&](CircuitLiteral more) {
    return sampler.Count(circuit_.And(counted, more), numbers);
  };
  for (std::size_t other = 0; other < due.size(); ++other) {
    if (other == at) {
      continue;
    }
    const std::optional<Natural> asked =
        values_beside(due[other].weighing.guard);
    // An item is picked only where its distribution is asked for, so the
    // values beside it are among those beside the guard, and all of them where
    // there are as many.
    if (!asked.has_value() ||
        std::ranges::any_of(due[other].items, [&](CircuitLiteral item) {
          return values_beside(item) != asked;
        })) {
      return true;
    }
  }
  return false;
}

auto ConstraintProblem::ItemsOf(const Weighing& weighing) -> CircuitBits {
  const StatedDistribution& stated = distributions_[weighing.distribution];
  CircuitBits items;
  const auto add = [&](CircuitLiteral member, std::int64_t weight) {
    items.push_back(
        circuit_.And(weighing.guard, circuit_.And(member, Truth(weight))));
  };
  for (std::size_t i = 0; i < stated.items.size(); ++i) {
    add(weighing.members[i], stated.items[i].weight);
  }
  if (stated.default_weight.has_value()) {
    add(weighing.unnamed, *stated.default_weight);
  }
  return items;
}

auto ConstraintProblem::WaysToSettle(
    PartialAnswer& answer, const Weighing& weighing)
    -> std::optional<CircuitBits> {
  // Enough for a weight of a few bits; past it, counting costs less than asking
  // about each.
  constexpr std::size_t kMostValues = 16;
  CircuitBits ways;
  if (answer.CanHold(weighing.guard.Negated())) {
    ways.push_back(weighing.guard.Negated());
  }
  CircuitBits numbers = ReadToWeigh(weighing);
  std::ranges::sort(numbers, {}, &CircuitLiteral::Node);
  const auto same = std::ranges::unique(numbers, {}, &CircuitLiteral::Node);
  numbers.erase(same.begin(), same.end());
  // Each bit parts every value found of the bits before it in two.
  CircuitBits values{weighing.guard};
  for (const CircuitLiteral bit : numbers) {
    CircuitBits parted;
    for (const CircuitLiteral value : values) {
      for (const CircuitLiteral side : {bit, bit.Negated()}) {
        const CircuitLiteral with = circuit_.And(value, side);
        if (answer.CanHold(with)) {
          parted.push_back(with);
        }
      }
    }
    if (parted.size() > kMostValues) {
      return std::nullopt;
    }
    values = std::move(parted);
  }
  std::ranges::copy(values, std::back_inserter(ways));
  return ways;
}

auto ConstraintProblem::Candidates(
    PartialAnswer& answer, const Weighing& weighing)
    -> std::optional<std::vector<WeightedValues>> {
  std::vector<WeightedValues> candidates;
  const std::optional<bool> asked = answer.BackboneValue(weighing.guard);
  if (!asked.has_value()) {
    return std::nullopt;
  }
  if (!*asked) {
    return candidates;
  }
  const StatedDistribution& stated = distributions_[weighing.distribution];
  const auto known =
      [&](std::int64_t term) -> std::optional<std::vector<bool>> {
    std::vector<bool> bits;
    for (const CircuitLiteral bit : Bits(term)) {
      const std::optional<bool> value = answer.BackboneValue(bit);
      if (!value.has_value()) {
        return std::nullopt;
      }
      bits.push_back(*value);
    }
    return bits;
  };
  // A range's bounds in the order it compares them: a signed bound has its
  // sign bit turned over, which orders two's complement values as unsigned
  // ones.
  const auto ordered = [&](std::vector<bool> bound) {
    if (stated.is_signed && !bound.empty()) {
      bound.back() = !bound.back();
    }
    return Natural::FromBits(bound);
  };
  const auto weigh = [&](CircuitLiteral member, Natural weight) {
    if (!weight.IsZero()) {
      candidates.push_back(
          WeightedValues{.member = member, .weight = std::move(weight)});
    }
  };
  for (std::size_t i = 0; i < stated.items.size(); ++i) {
    const StatedItem& item = stated.items[i];
    const auto low = known(item.low);
    const auto high = known(item.high);
    const auto each = known(item.weight);
    if (!low.has_value() || !high.has_value() || !each.has_value()) {
      return std::nullopt;
    }
    Natural weight = Natural::FromBits(*each);
    if (item.per_value) {
      const Natural first = ordered(*low);
      const Natural last = ordered(*high);
      weight = last < first ? Natural{} : weight * (last - first + Natural{1});
    }
    weigh(weighing.members[i], std::move(weight));
  }
  if (stated.default_weight.has_value()) {
    const auto weight = known(*stated.default_weight);
    if (!weight.has_value()) {
      return std::nullopt;
    }
    weigh(weighing.unnamed, Natural::FromBits(*weight));
  }
  return candidates;
}

void ConstraintProblem::Pick(
    PartialAnswer& answer, std::vector<WeightedValues> candidates) {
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
    if (answer.CanHold(candidates[picked].member)) {
      answer.Require(candidates[picked].member);
      return;
    }
    candidates.erase(candidates.begin() + static_cast<std::ptrdiff_t>(picked));
  }
  for (const WeightedValues& last : candidates) {
    answer.Require(last.member);
  }
}

auto ConstraintProblem::DrawInputs(
    const PartialAnswer& answer, std::span<const std::uint32_t> inputs)
    -> bool {
  if (inputs.empty()) {
    return true;
  }
  const std::optional<std::vector<bool>> value =
      ConstraintSampler(circuit_, runtime_->Randomize().NodeBudget())
          .Draw(answer.Condition(), inputs, CallGenerator());
  if (!value.has_value()) {
    return false;
  }
  for (std::size_t i = 0; i < inputs.size(); ++i) {
    answer_[inputs[i]] = (*value)[i];
  }
  return true;
}

auto ConstraintProblem::Orderings() const -> std::vector<Precedence> {
  std::vector<Precedence> orderings;
  for (const auto& [before, after] : order_) {
    orderings.push_back(
        Precedence{.first = InputsOf(before), .after = InputsOf(after)});
  }
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    if (!arrays_[a].size.has_value()) {
      continue;
    }
    orderings.push_back(
        Precedence{
            .first = variables_[*arrays_[a].size].inputs,
            .after = HeldInputs(a)});
  }
  return orderings;
}

auto ConstraintProblem::Groups() -> std::vector<std::uint32_t> {
  InputClasses classes(circuit_.InputCount());
  // A variable is drawn whole, its bits no constraint reads among them.
  for (const Variable& variable : variables_) {
    classes.Join(variable.inputs);
  }
  for (const Hard& hard : hard_) {
    classes.Join(InputsRead(hard.asks));
  }
  for (const Soft& soft : soft_) {
    classes.Join(InputsRead(Asked(soft)));
  }
  // An ordering's two sides are drawn together.
  for (const Precedence& ordering : Orderings()) {
    std::vector<std::uint32_t> both = ordering.first;
    both.insert(both.end(), ordering.after.begin(), ordering.after.end());
    classes.Join(both);
  }
  std::vector<std::uint32_t> group(circuit_.InputCount());
  for (std::uint32_t input = 0; input < group.size(); ++input) {
    group[input] = classes.Leader(input);
  }
  return group;
}

auto ConstraintProblem::Heights() const -> std::vector<std::size_t> {
  const std::vector<Precedence> orderings = Orderings();
  std::vector<Raise> above;
  above.reserve(orderings.size());
  for (const Precedence& ordering : orderings) {
    above.push_back(
        Raise{.from = ordering.after, .to = ordering.first, .by = 1});
  }
  std::vector<std::size_t> height(circuit_.InputCount(), 0);
  const auto above_the_last = [&](std::size_t v) {
    for (const std::uint32_t input : variables_[v].inputs) {
      height[input] = 1;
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
    for (const DefinedBit& defined : defined_) {
      height[defined.input] = std::ranges::min(
          defined.settled_by | std::views::transform([&](std::uint32_t input) {
            return height[input];
          }));
    }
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

auto ConstraintProblem::Precedences(const ConstraintInputs& read) const
    -> std::vector<Precedence> {
  std::vector<Precedence> precedences = Orderings();
  std::vector<bool> random(circuit_.InputCount(), false);
  for (const Variable& variable : variables_) {
    for (const std::uint32_t input : variable.inputs) {
      random[input] = true;
    }
  }
  // Each other random variable of a constraint reading a value not yet known
  // is chosen a step after the variables the value waits for, which are state
  // variables to the constraint once held (LRM 18.5.11).
  for (const auto* constraints : {&read.hard, &read.soft}) {
    for (const std::vector<std::uint32_t>& support : *constraints) {
      std::unordered_set<std::size_t> awaited;
      for (const PendingValue& value : pending_) {
        if (ReadsAny(support, value.inputs)) {
          awaited.insert(value.awaits.begin(), value.awaits.end());
        }
      }
      if (awaited.empty()) {
        continue;
      }
      std::vector<std::uint32_t> first;
      for (const std::size_t v : awaited) {
        std::ranges::copy(variables_[v].inputs, std::back_inserter(first));
      }
      std::ranges::sort(first);
      std::vector<std::uint32_t> after;
      for (const std::uint32_t input : support) {
        if (random[input] && !std::ranges::binary_search(first, input)) {
          after.push_back(input);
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
  std::vector<std::size_t> depth(circuit_.InputCount(), 0);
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
    if (!variable.random || variable.size_of.has_value()) {
      continue;
    }
    WriteBits(
        variable.lent, *variable.type, DrawnBits(variable), variable.chosen);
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
  for (const RandomArray& array : arrays_) {
    if (!array.enabled) {
      continue;
    }
    const bool drawn = array.size.has_value() && variables_[*array.size].random;
    array.part.owner->ForgetFrom(
        array.part.path,
        drawn ? DrawnCount(variables_[*array.size]) : array.resize.count());
  }
  std::vector<std::pair<std::size_t, std::uint64_t>> sizes;
  for (const Variable& variable : variables_) {
    if (variable.random && variable.size_of.has_value()) {
      sizes.emplace_back(*variable.size_of, DrawnCount(variable));
    }
  }
  ResizeArrays(std::move(sizes));
}

}  // namespace lyra::runtime
