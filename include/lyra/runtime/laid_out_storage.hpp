#pragma once

#include <new>

#include "lyra/runtime/tail.hpp"
#include "lyra/support/allocate.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/element_type.hpp"
#include "lyra/value/frame_bound.hpp"
#include "lyra/value/laid_out_value.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

// The storage of a value laid out by its type -- a structure, a union, a tuple,
// a fixed-size unpacked array -- whose type the library is told where the
// holder is built, with how a value of it starts (LRM Table 6-7): the type,
// then the value laid out by it, inline at the holder's tail or spilled into
// storage allocated where the holder is built. So the value has one address
// for as long as the holder lives.
//
// The value is built where the holder is, at its type's default, as words
// storage fills its words; the value a declaration gives takes its place, and
// every value assigned afterwards assigns into it.
class LaidOutStorage : public TailValue<LaidOutStorage> {
 public:
  using Owned = value::LaidOutValue;

  explicit LaidOutStorage(const value::ElementType& held)
      : TailValue<LaidOutStorage>(SpilledValueOf(held)), held_(&held) {
    if (!this->IsSpilled()) {
      held.BuildDefault(this->Bytes());
    }
  }
  LaidOutStorage(const LaidOutStorage&) = delete;
  auto operator=(const LaidOutStorage&) -> LaidOutStorage& = delete;
  LaidOutStorage(LaidOutStorage&&) = delete;
  auto operator=(LaidOutStorage&&) -> LaidOutStorage& = delete;
  ~LaidOutStorage() {
    Type().Destroy(this->Bytes());
    if (this->IsSpilled()) {
      support::Deallocate{std::align_val_t{Type().Align()}}(this->Bytes());
    }
  }

  [[nodiscard]] auto Type() const -> const value::ValueType& {
    return held_->Type();
  }
  // The type held, with how a value of it starts, which storage made like
  // this one is built from.
  [[nodiscard]] auto Held() const -> const value::ElementType& {
    return *held_;
  }

  // What a value of the type `held` states takes.
  [[nodiscard]] static auto ValueLayoutFor(const value::ElementType& held)
      -> support::Layout {
    return held.Type().Layout();
  }
  [[nodiscard]] auto ValueLayout() const -> support::Layout {
    return ValueLayoutFor(*held_);
  }

  // The value where it lies.
  [[nodiscard]] auto Get() const -> const void* {
    return this->Bytes();
  }

  // Whether the value at `bytes` is the one held, taking it, the value held as
  // the owned type, which this holder keeps only as bytes and so copies, and a
  // copy of the one at `bytes`.
  [[nodiscard]] auto IsBitIdenticalTo(const void* bytes) const -> bool {
    return Type().BitIdentical(this->Bytes(), bytes);
  }
  void AssignBytes(const void* bytes) {
    Type().Assign(this->Bytes(), bytes);
  }
  // Ends the value held and begins another in its place, a copy of the one at
  // `bytes`, so what a value keeps through every assignment is the new one's.
  void EmplaceBytes(const void* bytes) {
    if (this->Bytes() == bytes) {
      return;
    }
    Type().Destroy(this->Bytes());
    Type().Copy(bytes, this->Bytes());
  }
  [[nodiscard]] auto AsOwned() const -> Owned {
    return ToOwned(this->Bytes());
  }
  [[nodiscard]] auto ToOwned(const void* bytes) const -> Owned {
    return Owned(value::AnyValue::CopyOf(Type(), bytes));
  }

 private:
  // Storage of its own holding the default of the type `held` states, where a
  // value of it does not lie inline, and none where it does.
  static auto SpilledValueOf(const value::ElementType& held) -> void* {
    const support::Layout layout = ValueLayoutFor(held);
    if (value::LiesInline(layout)) {
      return nullptr;
    }
    auto spilled = support::Allocate(layout);
    held.BuildDefault(spilled.get());
    return spilled.release();
  }

  const value::ElementType* held_;
};

}  // namespace lyra::runtime
