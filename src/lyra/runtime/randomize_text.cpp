#include "lyra/runtime/randomize_text.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <tuple>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

// Calls `visit` on each field of `one`, a thing told, in the order it lists
// them.
template <class T, class Visit>
void VisitFields(T& one, const Visit& visit) {
  std::apply([&](auto... field) { (visit(one.*field), ...); }, one.kFields);
}

// Folds the fields of one thing told into `seed`.
class HashFields {
 public:
  explicit HashFields(std::size_t& seed) : seed_(&seed) {
  }

  void operator()(bool value) const {
    base::HashField(*seed_, value);
  }
  void operator()(std::uint32_t value) const {
    base::HashField(*seed_, value);
  }
  void operator()(std::int64_t value) const {
    base::HashField(*seed_, value);
  }
  void operator()(StatedUnary value) const {
    base::HashField(*seed_, value);
  }
  void operator()(BinaryOperator value) const {
    base::HashField(*seed_, value);
  }
  void operator()(EvaluationErrorKind value) const {
    base::HashField(*seed_, value);
  }
  void operator()(Question value) const {
    base::HashField(*seed_, value);
  }
  void operator()(const Place& place) const {
    base::HashField(*seed_, place.at);
  }
  void operator()(const Extended& extended) const {
    (*this)(extended.place);
  }
  void operator()(const Assumed& assumed) const {
    (*this)(assumed.value);
    (*this)(assumed.is);
  }
  void operator()(const BitRun& bits) const {
    base::HashField(*seed_, bits.first);
    base::HashField(*seed_, bits.width);
  }
  void operator()(const EnumerationMembers& members) const {
    base::HashField(*seed_, members.declared.planes.data);
  }
  void operator()(const WrittenPlace& written) const {
    if (written.at.IsValid()) {
      base::HashField(*seed_, written.at.Line());
      base::HashField(*seed_, written.at.Column());
    }
  }
  template <class T>
  void operator()(const std::optional<T>& value) const {
    base::HashField(*seed_, value.has_value());
    if (value.has_value()) {
      (*this)(*value);
    }
  }
  template <class T>
  void operator()(const std::vector<T>& values) const {
    base::HashField(*seed_, values.size());
    for (const T& value : values) {
      (*this)(value);
    }
  }

 private:
  std::size_t* seed_;
};

// Calls `read` on each place a thing told reads and `extended` on each it tells
// more of, in the order of its fields. Every kind of field is named, so a new
// one says whether it holds a place.
template <class Read, class Extend>
void VisitPlaces(Told& told, const Read& read, const Extend& extend) {
  const Overloaded visit{
      [](const bool&) {},
      [](const std::uint32_t&) {},
      [](const std::int64_t&) {},
      [](const StatedUnary&) {},
      [](const BinaryOperator&) {},
      [](const EvaluationErrorKind&) {},
      [](const Question&) {},
      [](const BitRun&) {},
      [](const std::vector<BitRun>&) {},
      [](const std::optional<EnumerationMembers>&) {},
      [](const WrittenPlace&) {},
      [&](Place& place) { read(place); },
      [&](Extended& extended) { extend(extended.place); },
      [&](std::optional<Extended>& extended) {
        if (extended.has_value()) {
          extend(extended->place);
        }
      },
      [&](std::vector<Place>& places) {
        for (Place& place : places) {
          read(place);
        }
      },
      [&](std::vector<Assumed>& assuming) {
        for (Assumed& assumed : assuming) {
          read(assumed.value);
          read(assumed.is);
        }
      }};
  std::visit([&]<class T>(T& one) { VisitFields(one, visit); }, told);
}

}  // namespace

auto WrittenPlace::operator==(const WrittenPlace& other) const -> bool {
  if (!at.IsValid() || !other.at.IsValid()) {
    return at.IsValid() == other.at.IsValid();
  }
  return at.Line() == other.at.Line() && at.Column() == other.at.Column() &&
         std::string_view(at.File()) == other.at.File();
}

auto HashOf(const Told& told) -> std::size_t {
  std::size_t seed = told.index();
  std::visit(
      [&]<class T>(const T& one) { VisitFields(one, HashFields(seed)); }, told);
  return seed;
}

auto BytesOf(const Told& told) -> std::size_t {
  std::size_t bytes = sizeof(Told);
  const auto count = [&](const auto& field) {
    if constexpr (requires { field.size(); }) {
      bytes += field.size() * sizeof(field.front());
    }
  };
  std::visit([&]<class T>(const T& one) { VisitFields(one, count); }, told);
  return bytes;
}

auto InputWordCountOf(const Told& told) -> std::uint32_t {
  const auto words = [](std::uint32_t width) {
    return static_cast<std::uint32_t>(value::WordCountForBits(width));
  };
  if (const auto* variable = std::get_if<TellVariable>(&told)) {
    return variable->chosen ? 0 : words(variable->width);
  }
  if (const auto* bits = std::get_if<TellChosenBits>(&told)) {
    return words(bits->width);
  }
  if (const auto* held = std::get_if<TellHeld>(&told)) {
    return words(held->width);
  }
  return std::holds_alternative<TellSizedArray>(told) ? 2 : 0;
}

auto ReadsOf(Told told) -> std::vector<Place> {
  std::vector<Place> reads;
  VisitPlaces(
      told, [&](const Place& place) { reads.push_back(place); },
      [](const Place&) {});
  return reads;
}

auto ExtendsOf(Told told) -> std::vector<Place> {
  std::vector<Place> extends;
  VisitPlaces(
      told, [](const Place&) {},
      [&](const Place& place) { extends.push_back(place); });
  return extends;
}

auto PartOf(
    std::span<const Told* const> whole, std::span<const std::uint32_t> input_at,
    std::vector<Place> places) -> TextPart {
  TextPart part;
  part.text.reserve(places.size());
  std::unordered_map<std::uint32_t, std::uint32_t> renumbered;
  renumbered.reserve(places.size());
  const auto renumber = [&](Place& place) {
    place.at = renumbered.at(place.at);
  };
  for (const Place& place : places) {
    Told told = *whole[place.at];
    VisitPlaces(told, renumber, renumber);
    const std::uint32_t words = InputWordCountOf(told);
    for (std::uint32_t word = 0; word < words; ++word) {
      part.input_at.push_back(input_at[place.at] + word);
    }
    renumbered.emplace(place.at, static_cast<std::uint32_t>(part.text.size()));
    part.text.push_back(std::move(told));
  }
  part.places = std::move(places);
  return part;
}

}  // namespace lyra::runtime
