#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <tuple>
#include <variant>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/value/enumeration.hpp"

namespace lyra::runtime {

// One statement of what a `randomize()` call asks (LRM 18.6.1, 18.12), as the
// things the program's code tells one after another: each variable, each
// operation, each constraint. It names no storage and no value the program
// holds. Storage is named by where the statement first told it, so two
// statements naming different objects the same way are one text, as LLVM's
// FunctionComparator numbers the values of two functions it compares; and a
// value the program holds is an input of the text, put in when what it asks is
// worked out. What a text asks therefore follows from the text and the values
// of its inputs alone.

// What a text told at one place: a value, a variable, a primary, a set being
// named.
struct Place {
  std::uint32_t at = 0;

  auto operator==(const Place&) const -> bool = default;
};
// The place of something this one tells more of, so what reads that reads this
// too.
struct Extended {
  Place place;

  auto operator==(const Extended&) const -> bool = default;
};

// The one of `told`, which are in the order of their places, told at `place`;
// none where something else was.
template <class T>
[[nodiscard]] auto IndexToldAt(const std::vector<T>& told, Place place)
    -> std::optional<std::size_t> {
  const auto it = std::ranges::lower_bound(
      told, place.at, {}, [](const T& one) { return one.place.at; });
  if (it == told.end() || it->place != place) {
    return std::nullopt;
  }
  return static_cast<std::size_t>(it - told.begin());
}

// Bits of an integral variable, from bit `first` up.
struct BitRun {
  std::uint64_t first = 0;
  std::uint64_t width = 0;

  auto operator==(const BitRun&) const -> bool = default;
};

// The members an enumeration declares, which are constant data its unit states
// once, so the same data is the same enumeration.
struct EnumerationMembers {
  value::Enumeration declared;

  auto operator==(const EnumerationMembers& other) const -> bool {
    return declared.planes.data == other.declared.planes.data &&
           declared.names.data == other.declared.names.data;
  }
};

// Where the design wrote something, the same wherever a program states the same
// file, line and column.
struct WrittenPlace {
  base::SourceLocation at;

  auto operator==(const WrittenPlace& other) const -> bool;
};

// That the statement is of the answers giving `value` the value of `is`, which
// reads nothing the call chooses.
struct Assumed {
  Place value;
  Place is;

  auto operator==(const Assumed&) const -> bool = default;
};

// Each thing told lists its fields once, in `kFields`, by which it is hashed,
// what it reads is found, and its places are renumbered.

// An integral random variable (LRM 18.4), a value of the statement. It is
// chosen, or held at the value it has, which is then an input. `cyclic` is
// whether it is a chosen `randc` one, and `within` the array it is an element
// of, where the program chooses that array's size.
struct TellVariable {
  std::uint32_t width = 0;
  bool chosen = false;
  bool cyclic = false;
  std::optional<EnumerationMembers> members;
  std::optional<Extended> within;

  static constexpr std::tuple kFields{
      &TellVariable::width, &TellVariable::chosen, &TellVariable::cyclic,
      &TellVariable::members, &TellVariable::within};
  auto operator==(const TellVariable&) const -> bool = default;
};
// The call chooses only the bits `chosen` of a variable told as chosen, and
// what the variable holds now, an input, is what the others are (LRM 18.11).
struct TellChosenBits {
  Extended variable;
  std::uint32_t width = 0;
  std::vector<BitRun> chosen;

  static constexpr std::tuple kFields{
      &TellChosenBits::variable, &TellChosenBits::width,
      &TellChosenBits::chosen};
  auto operator==(const TellChosenBits&) const -> bool = default;
};
// A size is an `int` (LRM 7.5.2).
inline constexpr std::uint32_t kSizeWidth = 32;
// A dynamic array or a queue declared random (LRM 18.4). Its length now, and
// its length before the call grew it, are inputs. `joins_later` is whether the
// objects its elements name join the call once its size is chosen. `within` is
// the array it lies in, where it lies in one, and `position` where that one
// holds it.
struct TellSizedArray {
  std::int64_t largest_size = 0;
  bool joins_later = false;
  std::optional<Extended> within;
  std::int64_t position = 0;

  static constexpr std::tuple kFields{
      &TellSizedArray::largest_size, &TellSizedArray::joins_later,
      &TellSizedArray::within, &TellSizedArray::position};
  auto operator==(const TellSizedArray&) const -> bool = default;
};
// Storage a primary names that is no variable told and no array.
struct TellStorage {
  static constexpr std::tuple<> kFields{};
  auto operator==(const TellStorage&) const -> bool = default;
};

// A value the statement reads and does not choose, which is an input.
struct TellHeld {
  std::uint32_t width = 0;

  static constexpr std::tuple kFields{&TellHeld::width};
  auto operator==(const TellHeld&) const -> bool = default;
};
// Why a value a constraint reads has none (LRM 18.5.12): it is reached through
// a null object handle (LRM 8.4) or a null virtual interface (LRM 25.9), it is
// an element its random array does not hold, or it is a member of a tagged
// union the tag does not name (LRM 7.3.2).
enum class EvaluationErrorKind : std::uint8_t {
  kNullObject,
  kNullInterface,
  kNoElement,
  kWrongTag,
};
// A value that has none, and where the design wrote what failed.
struct TellNoValue {
  EvaluationErrorKind kind = EvaluationErrorKind::kNullObject;
  WrittenPlace at;

  static constexpr std::tuple kFields{&TellNoValue::kind, &TellNoValue::at};
  auto operator==(const TellNoValue&) const -> bool = default;
};

// An operation over values of the statement (LRM 11.4, 20.8.1, 20.9), each
// making one.
enum class StatedUnary : std::uint8_t {
  kNegate,
  kBitwiseNot,
  kReduceAnd,
  kReduceOr,
  kReduceXor,
  kLogicalNot,
  kCountOnes,
  kCeilingLog2,
};
struct TellUnary {
  StatedUnary op = StatedUnary::kNegate;
  Place a;

  static constexpr std::tuple kFields{&TellUnary::op, &TellUnary::a};
  auto operator==(const TellUnary&) const -> bool = default;
};
struct TellBinary {
  BinaryOperator op = BinaryOperator::kAdd;
  Place a;
  Place b;

  static constexpr std::tuple kFields{
      &TellBinary::op, &TellBinary::a, &TellBinary::b};
  auto operator==(const TellBinary&) const -> bool = default;
};
// Equality, each operand read as the value `assuming` gives it, where it gives
// it one.
struct TellEqual {
  Place a;
  Place b;
  std::vector<Assumed> assuming;

  static constexpr std::tuple kFields{
      &TellEqual::a, &TellEqual::b, &TellEqual::assuming};
  auto operator==(const TellEqual&) const -> bool = default;
};
struct TellSelect {
  Place condition;
  Place then_value;
  Place else_value;

  static constexpr std::tuple kFields{
      &TellSelect::condition, &TellSelect::then_value, &TellSelect::else_value};
  auto operator==(const TellSelect&) const -> bool = default;
};
struct TellResize {
  Place a;
  std::uint32_t width = 0;
  bool sign_extend = false;

  static constexpr std::tuple kFields{
      &TellResize::a, &TellResize::width, &TellResize::sign_extend};
  auto operator==(const TellResize&) const -> bool = default;
};
struct TellSlice {
  Place a;
  Place position;
  std::uint32_t width = 0;

  static constexpr std::tuple kFields{
      &TellSlice::a, &TellSlice::position, &TellSlice::width};
  auto operator==(const TellSlice&) const -> bool = default;
};
struct TellReverseBlocks {
  Place a;
  std::int64_t block = 0;

  static constexpr std::tuple kFields{
      &TellReverseBlocks::a, &TellReverseBlocks::block};
  auto operator==(const TellReverseBlocks&) const -> bool = default;
};

// Whether a value is one of several (LRM 11.4.13): begun, each of them named,
// and the bit that says so made.
struct TellMembership {
  Place of;
  std::vector<Assumed> assuming;

  static constexpr std::tuple kFields{
      &TellMembership::of, &TellMembership::assuming};
  auto operator==(const TellMembership&) const -> bool = default;
};
struct TellMembershipValue {
  Extended membership;
  Place value;
  Place present;
  std::vector<Assumed> assuming;

  static constexpr std::tuple kFields{
      &TellMembershipValue::membership, &TellMembershipValue::value,
      &TellMembershipValue::present, &TellMembershipValue::assuming};
  auto operator==(const TellMembershipValue&) const -> bool = default;
};
struct TellMembershipHolds {
  Place membership;

  static constexpr std::tuple kFields{&TellMembershipHolds::membership};
  auto operator==(const TellMembershipHolds&) const -> bool = default;
};

// What a constraint reads of an array whose size the call may choose (LRM
// 18.4): the size, told once for the array and extending it; whether the size
// holds a position; whether it passes what the array holds now; and a value
// nothing constrains, as wide as `like`.
struct TellSizeOf {
  Extended array;

  static constexpr std::tuple kFields{&TellSizeOf::array};
  auto operator==(const TellSizeOf&) const -> bool = default;
};
struct TellHoldsPosition {
  Place array;
  std::int64_t position = 0;

  static constexpr std::tuple kFields{
      &TellHoldsPosition::array, &TellHoldsPosition::position};
  auto operator==(const TellHoldsPosition&) const -> bool = default;
};
struct TellPastStorage {
  Place array;

  static constexpr std::tuple kFields{&TellPastStorage::array};
  auto operator==(const TellPastStorage&) const -> bool = default;
};
struct TellUnconstrained {
  Place like;

  static constexpr std::tuple kFields{&TellUnconstrained::like};
  auto operator==(const TellUnconstrained&) const -> bool = default;
};
// A `foreach` or a reduction over the array is stated once its size is held
// (LRM 18.5.7.1).
struct TellWaitsForSize {
  Extended array;

  static constexpr std::tuple kFields{&TellWaitsForSize::array};
  auto operator==(const TellWaitsForSize&) const -> bool = default;
};

// A value the program computes from random variables (LRM 18.5.11): begun, what
// it is computed from named, and the value that stands for it until it is
// known; and what stands for a name whose part follows from a value not known.
struct TellComputation {
  static constexpr std::tuple<> kFields{};
  auto operator==(const TellComputation&) const -> bool = default;
};
struct TellComputationReads {
  Extended computation;
  Place value;

  static constexpr std::tuple kFields{
      &TellComputationReads::computation, &TellComputationReads::value};
  auto operator==(const TellComputationReads&) const -> bool = default;
};
struct TellComputationUnknown {
  Place computation;
  std::uint32_t width = 0;

  static constexpr std::tuple kFields{
      &TellComputationUnknown::computation, &TellComputationUnknown::width};
  auto operator==(const TellComputationUnknown&) const -> bool = default;
};
struct TellUnnamedPart {
  Place why;
  std::uint32_t width = 0;

  static constexpr std::tuple kFields{
      &TellUnnamedPart::why, &TellUnnamedPart::width};
  auto operator==(const TellUnnamedPart&) const -> bool = default;
};

// A primary an ordering, a `disable soft` or a soft constraint's own text names
// (LRM 18.5.9, 18.5.13.2), each lying in a variable the source declares: bits
// of storage, the size of an array, each element it holds, every part of the
// variable, no part, or one at a position the call chooses, which may turn out
// to be any of the primaries then named for it.
struct TellPrimaryBits {
  Place declared;
  Place storage;
  BitRun bits;

  static constexpr std::tuple kFields{
      &TellPrimaryBits::declared, &TellPrimaryBits::storage,
      &TellPrimaryBits::bits};
  auto operator==(const TellPrimaryBits&) const -> bool = default;
};
struct TellPrimarySize {
  Place declared;
  Place array;

  static constexpr std::tuple kFields{
      &TellPrimarySize::declared, &TellPrimarySize::array};
  auto operator==(const TellPrimarySize&) const -> bool = default;
};
struct TellPrimaryElements {
  Place declared;
  Place array;

  static constexpr std::tuple kFields{
      &TellPrimaryElements::declared, &TellPrimaryElements::array};
  auto operator==(const TellPrimaryElements&) const -> bool = default;
};
struct TellPrimaryEveryPart {
  Place declared;

  static constexpr std::tuple kFields{&TellPrimaryEveryPart::declared};
  auto operator==(const TellPrimaryEveryPart&) const -> bool = default;
};
struct TellPrimaryNoPart {
  static constexpr std::tuple<> kFields{};
  auto operator==(const TellPrimaryNoPart&) const -> bool = default;
};
struct TellPrimaryPlacedBy {
  Place position;

  static constexpr std::tuple kFields{&TellPrimaryPlacedBy::position};
  auto operator==(const TellPrimaryPlacedBy&) const -> bool = default;
};
struct TellPrimaryMayBe {
  Extended placed;
  Place part;

  static constexpr std::tuple kFields{
      &TellPrimaryMayBe::placed, &TellPrimaryMayBe::part};
  auto operator==(const TellPrimaryMayBe&) const -> bool = default;
};

// The constraints: one every answer meets, one an answer meets where it can,
// what drops such a one told before it, and an ordering (LRM 18.5, 18.5.9,
// 18.5.13).
struct TellRequire {
  Place condition;

  static constexpr std::tuple kFields{&TellRequire::condition};
  auto operator==(const TellRequire&) const -> bool = default;
};
struct TellPrefer {
  Place condition;
  std::vector<Place> named;

  static constexpr std::tuple kFields{
      &TellPrefer::condition, &TellPrefer::named};
  auto operator==(const TellPrefer&) const -> bool = default;
};
struct TellDisableSoft {
  Place target;
  Place guard;

  static constexpr std::tuple kFields{
      &TellDisableSoft::target, &TellDisableSoft::guard};
  auto operator==(const TellDisableSoft&) const -> bool = default;
};
struct TellSolveBefore {
  Place before;
  Place after;

  static constexpr std::tuple kFields{
      &TellSolveBefore::before, &TellSolveBefore::after};
  auto operator==(const TellSolveBefore&) const -> bool = default;
};

// A distribution (LRM 18.5.3): begun, its items named, and required or
// preferred.
struct TellDistribution {
  Place subject;
  bool is_signed = false;

  static constexpr std::tuple kFields{
      &TellDistribution::subject, &TellDistribution::is_signed};
  auto operator==(const TellDistribution&) const -> bool = default;
};
struct TellDistributionItem {
  Extended distribution;
  Place low;
  Place high;
  Place weight;
  bool per_value = false;

  static constexpr std::tuple kFields{
      &TellDistributionItem::distribution, &TellDistributionItem::low,
      &TellDistributionItem::high, &TellDistributionItem::weight,
      &TellDistributionItem::per_value};
  auto operator==(const TellDistributionItem&) const -> bool = default;
};
struct TellDistributionDefault {
  Extended distribution;
  Place weight;

  static constexpr std::tuple kFields{
      &TellDistributionDefault::distribution, &TellDistributionDefault::weight};
  auto operator==(const TellDistributionDefault&) const -> bool = default;
};
struct TellDistributionRequire {
  Place distribution;
  Place guard;

  static constexpr std::tuple kFields{
      &TellDistributionRequire::distribution, &TellDistributionRequire::guard};
  auto operator==(const TellDistributionRequire&) const -> bool = default;
};
struct TellDistributionPrefer {
  Place distribution;
  Place guard;
  std::vector<Place> named;

  static constexpr std::tuple kFields{
      &TellDistributionPrefer::distribution, &TellDistributionPrefer::guard,
      &TellDistributionPrefer::named};
  auto operator==(const TellDistributionPrefer&) const -> bool = default;
};

// Values that differ pairwise (LRM 18.5.4): begun, each named with the bit
// saying it is one of them, and required.
struct TellUniqueSet {
  static constexpr std::tuple<> kFields{};
  auto operator==(const TellUniqueSet&) const -> bool = default;
};
struct TellUniqueMember {
  Extended set;
  Place value;
  Place present;

  static constexpr std::tuple kFields{
      &TellUniqueMember::set, &TellUniqueMember::value,
      &TellUniqueMember::present};
  auto operator==(const TellUniqueMember&) const -> bool = default;
};
struct TellUniqueRequire {
  Place set;
  Place guard;

  static constexpr std::tuple kFields{
      &TellUniqueRequire::set, &TellUniqueRequire::guard};
  auto operator==(const TellUniqueRequire&) const -> bool = default;
};

// What the program's code asks of a value it told, by whose answer it goes on,
// so the answer shows in what is told next. Whether a guard admits what it
// guards is a constraint as well: one that has no value fails the call (LRM
// 18.5.12). It does not admit it where it is false, nor where it has no value,
// and where it reads a random variable what it guards holds where it does.
// Whether a value is held at a truth; whether a condition leaves out what it
// selects where it holds one, as it does where it has no value, which selects
// nothing (LRM 11.4.11). Whether the text of a value reads what the call
// chooses, and the value of one that reads none, its bits above 64 dropped.
// Whether a value reads none not known yet, and whether all a computation reads
// is held.
enum class Question : std::uint8_t {
  kAdmits,
  kHeldTrue,
  kHeldFalse,
  kUnselectedByTrue,
  kUnselectedByFalse,
  kChooses,
  kKnown,
  kHeldValue,
  kComputationReady,
};
struct TellAsk {
  Question question = Question::kAdmits;
  Place of;

  static constexpr std::tuple kFields{&TellAsk::question, &TellAsk::of};
  auto operator==(const TellAsk&) const -> bool = default;
};

using Told = std::variant<
    TellVariable, TellChosenBits, TellSizedArray, TellStorage, TellHeld,
    TellNoValue, TellUnary, TellBinary, TellEqual, TellSelect, TellResize,
    TellSlice, TellReverseBlocks, TellMembership, TellMembershipValue,
    TellMembershipHolds, TellSizeOf, TellHoldsPosition, TellPastStorage,
    TellUnconstrained, TellWaitsForSize, TellComputation, TellComputationReads,
    TellComputationUnknown, TellUnnamedPart, TellPrimaryBits, TellPrimarySize,
    TellPrimaryElements, TellPrimaryEveryPart, TellPrimaryNoPart,
    TellPrimaryPlacedBy, TellPrimaryMayBe, TellRequire, TellPrefer,
    TellDisableSoft, TellSolveBefore, TellDistribution, TellDistributionItem,
    TellDistributionDefault, TellDistributionRequire, TellDistributionPrefer,
    TellUniqueSet, TellUniqueMember, TellUniqueRequire, TellAsk>;

[[nodiscard]] auto HashOf(const Told& told) -> std::size_t;

// How many bytes `told` holds, itself among them.
[[nodiscard]] auto BytesOf(const Told& told) -> std::size_t;

// How many words of input `told` takes: what a variable the call does not
// choose holds, what one it chooses only bits of holds, a value read, and an
// array's length now and before the call.
[[nodiscard]] auto InputWordCountOf(const Told& told) -> std::uint32_t;

// The places `told` reads, and those it tells more of, in the order of its
// fields.
[[nodiscard]] auto ReadsOf(Told told) -> std::vector<Place>;
[[nodiscard]] auto ExtendsOf(Told told) -> std::vector<Place>;

// Part of a text as a text of its own: what is told at some places of it, in
// their order, each place renumbered to where the part has it; the place in the
// whole of each; and which words of the whole's inputs are the part's.
struct TextPart {
  std::vector<Told> text;
  std::vector<Place> places;
  std::vector<std::uint32_t> input_at;
};
// The part of `whole` told at `places`, which are in increasing order and hold
// every place any of them reads. `input_at` is where the inputs of each place
// of the whole start among its words.
[[nodiscard]] auto PartOf(
    std::span<const Told* const> whole, std::span<const std::uint32_t> input_at,
    std::vector<Place> places) -> TextPart;

}  // namespace lyra::runtime
