#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <type_traits>
#include <utility>
#include <vector>

#include "lyra/base/fields.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/structural_walk.hpp"

namespace lyra::base {

// Writes a value as bytes a `Decoder` reads back as an equal value, taking it
// apart by the walk every structure is taken apart by: a number at eight
// bytes, least significant first, and a text after its length, so the bytes of
// one value end exactly where its walk ends. An id is written at its number,
// so bytes holding one are read back only where whoever reads them knows that
// number names the same thing it did for the writer.
class Encoder {
 public:
  void AddNumber(std::uint64_t value);
  void AddText(std::string_view text);

  template <typename Tag>
  void Interpret(Id<Tag> id) {
    AddNumber(id.value);
  }

  [[nodiscard]] auto Bytes() const -> const std::string& {
    return bytes_;
  }

 private:
  std::string bytes_;
};

// Reads what an `Encoder` wrote, piece by piece, in the order it was written.
// Each answers nothing where the bytes end first.
class Decoder {
 public:
  explicit Decoder(std::string_view bytes) : rest_(bytes) {
  }

  auto Number() -> std::optional<std::uint64_t>;
  auto Text() -> std::optional<std::string_view>;

  // Whether every byte has been read, which bytes holding one whole value end
  // with.
  [[nodiscard]] auto AtEnd() const -> bool {
    return rest_.empty();
  }

 private:
  std::string_view rest_;
};

template <typename E, typename T>
void Encode(E& encoder, const T& value) {
  WalkStructure(encoder, value);
}

// Whether `decoder` reads a value of type `T` its own way, as an encoder
// writing one its own way interprets it.
template <typename D, typename T>
concept ReadsItsOwnWay = requires(D& decoder) { decoder.template Read<T>(); };

template <typename T>
inline constexpr bool kIsVector = false;
template <typename T, typename Allocator>
inline constexpr bool kIsVector<std::vector<T, Allocator>> = true;

template <typename T>
inline constexpr bool kIsArray = false;
template <typename T, std::size_t N>
inline constexpr bool kIsArray<std::array<T, N>> = true;

namespace detail {

// A number read back as `T`, where it is one `T` holds: the walk wrote it as
// `T` converted to 64 bits, so it is that only where converting it back and
// forth gives it again.
template <typename T, typename D>
auto DecodeIntegral(D& decoder) -> std::optional<T> {
  const std::optional<std::uint64_t> number = decoder.Number();
  if (!number.has_value()) {
    return std::nullopt;
  }
  const auto value = static_cast<T>(*number);
  if (static_cast<std::uint64_t>(value) != *number) {
    return std::nullopt;
  }
  return value;
}

}  // namespace detail

// What `Encode` wrote of a value of type `T`, read back by the same walk; or
// nothing where the bytes do not hold one. A kind this does not read back -- an
// enumeration, a variant, a set -- does not compile.
template <typename T, typename D>
auto Decode(D& decoder) -> std::optional<T> {
  if constexpr (ReadsItsOwnWay<D, T>) {
    return decoder.template Read<T>();
  } else if constexpr (kIsId<T>) {
    const auto number = detail::DecodeIntegral<decltype(T::value)>(decoder);
    if (!number.has_value()) {
      return std::nullopt;
    }
    return T{*number};
  } else if constexpr (std::is_integral_v<T>) {
    return detail::DecodeIntegral<T>(decoder);
  } else if constexpr (std::is_same_v<T, std::string>) {
    const std::optional<std::string_view> text = decoder.Text();
    if (!text.has_value()) {
      return std::nullopt;
    }
    return std::string(*text);
  } else if constexpr (kIsOptional<T>) {
    const std::optional<bool> present = Decode<bool>(decoder);
    if (!present.has_value()) {
      return std::nullopt;
    }
    if (!*present) {
      return T{};
    }
    T value = Decode<typename T::value_type>(decoder);
    if (!value.has_value()) {
      return std::nullopt;
    }
    return std::optional<T>(std::in_place, std::move(value));
  } else if constexpr (kIsVector<T>) {
    const std::optional<std::size_t> count = Decode<std::size_t>(decoder);
    if (!count.has_value()) {
      return std::nullopt;
    }
    T elements;
    for (std::size_t i = 0; i < *count; ++i) {
      auto element = Decode<typename T::value_type>(decoder);
      if (!element.has_value()) {
        return std::nullopt;
      }
      elements.push_back(*std::move(element));
    }
    return elements;
  } else if constexpr (kIsArray<T>) {
    const std::optional<std::size_t> count = Decode<std::size_t>(decoder);
    if (!count.has_value() || *count != std::tuple_size_v<T>) {
      return std::nullopt;
    }
    T elements{};
    for (auto& element : elements) {
      auto read = Decode<typename T::value_type>(decoder);
      if (!read.has_value()) {
        return std::nullopt;
      }
      element = *std::move(read);
    }
    return elements;
  } else {
    static_assert(
        std::is_default_constructible_v<T>,
        "a value read back member by member is made first and filled in");
    T value{};
    bool whole = true;
    FieldAccess::ForEach(value, [&](auto& field) {
      if (!whole) {
        return;
      }
      auto read = Decode<std::remove_cvref_t<decltype(field)>>(decoder);
      if (!read.has_value()) {
        whole = false;
        return;
      }
      field = *std::move(read);
    });
    if (!whole) {
      return std::nullopt;
    }
    return value;
  }
}

}  // namespace lyra::base
