#pragma once

#include <cstddef>
#include <cstdint>
#include <cstring>

#include "lyra/runtime/tail.hpp"
#include "lyra/runtime/word_recycler.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/value/frame_bound.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/wide.hpp"

namespace lyra::runtime {

// The storage of an integral value wider than a word, whose width the library
// is told where the holder is built: the width, then the value's words, inline
// at the holder's tail or spilled into storage allocated where the holder is
// built. So the value has one address for as long as the holder lives -- a
// binding made before the declaration's value arrives names it already. The
// type fixes the value a declaration holds before anything writes it (LRM
// Table 6-7), so the storage holds that from the start.
template <value::StateDomain kDomain>
class WordsStorage : public TailValue<WordsStorage<kDomain>> {
 public:
  using Owned = value::WideVector<kDomain>;

  explicit WordsStorage(std::uint64_t width)
      : TailValue<WordsStorage>(
            value::LiesInline(ValueLayoutFor(width))
                ? nullptr
                : AllocateWords(BytesFor(width) / sizeof(std::uint64_t))),
        width_(width) {
    std::memset(this->Bytes(), 0, ByteSize());
    value::FillDefault(value::WideMutableViewAt(this->Bytes(), width, kDomain));
  }
  WordsStorage(const WordsStorage&) = delete;
  auto operator=(const WordsStorage&) -> WordsStorage& = delete;
  WordsStorage(WordsStorage&&) = delete;
  auto operator=(WordsStorage&&) -> WordsStorage& = delete;
  ~WordsStorage() {
    if (this->IsSpilled()) {
      DeallocateWords(
          static_cast<std::uint64_t*>(this->Bytes()),
          ByteSize() / sizeof(std::uint64_t));
    }
  }

  [[nodiscard]] auto Width() const -> std::uint64_t {
    return width_;
  }
  // The type of the value held, as a storage of a value laid out by its type
  // answers the type it is told.
  [[nodiscard]] auto Type() const -> const value::ValueType& {
    return value::IntegralValueType::Of(
               value::IntegralShape{
                   .width = width_,
                   .signedness = value::Signedness::kUnsigned,
                   .domain = kDomain})
        .Type();
  }
  [[nodiscard]] auto ByteSize() const -> std::size_t {
    return BytesFor(width_);
  }
  [[nodiscard]] auto ValueLayout() const -> support::Layout {
    return ValueLayoutFor(width_);
  }

  // What a value `width` bits wide takes.
  [[nodiscard]] static auto ValueLayoutFor(std::uint64_t width)
      -> support::Layout {
    return {.size = BytesFor(width), .align = alignof(std::uint64_t)};
  }

  // The value where it lies.
  [[nodiscard]] auto Get() const -> value::WideAt<kDomain> {
    return {.bytes = this->Bytes(), .width = width_};
  }

  // Whether the value at `bytes` is the one held, taking it, the value held as
  // the owned type, which this holder keeps only as words and so copies, and a
  // copy of the one at `bytes`.
  [[nodiscard]] auto IsBitIdenticalTo(const void* bytes) const -> bool {
    return std::memcmp(this->Bytes(), bytes, ByteSize()) == 0;
  }
  void AssignBytes(const void* bytes) {
    std::memmove(this->Bytes(), bytes, ByteSize());
  }
  // The value at `bytes` in place of the one held. An integral value is its
  // bits, so beginning one is assigning one.
  void EmplaceBytes(const void* bytes) {
    AssignBytes(bytes);
  }
  [[nodiscard]] auto AsOwned() const -> Owned {
    return ToOwned(this->Bytes());
  }
  [[nodiscard]] auto ToOwned(const void* bytes) const -> Owned {
    return Owned(width_, bytes);
  }

 private:
  [[nodiscard]] static auto BytesFor(std::uint64_t width) -> std::size_t {
    return value::IntegralBytesFor(width, kDomain);
  }

  std::uint64_t width_;
};

}  // namespace lyra::runtime
