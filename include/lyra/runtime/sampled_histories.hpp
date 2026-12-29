#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/concepts.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_witnesses_of.hpp"

namespace lyra::runtime {

// What one sampled value function keeps of a read whose variable is chosen
// where the read is made (LRM 16.9.3): the ticks of the function's clock that
// each variable the read can choose has settled. A member reached through a
// virtual interface lies in the instance the handle names (LRM 25.9), so what
// is kept from time zero on is that member of every instance, whole, and a
// read finds in it the part it names now.
class SampledHistories {
 public:
  SampledHistories() = default;
  SampledHistories(const SampledHistories&) = delete;
  auto operator=(const SampledHistories&) -> SampledHistories& = delete;
  SampledHistories(SampledHistories&&) = delete;
  auto operator=(SampledHistories&&) -> SampledHistories& = delete;
  ~SampledHistories() = default;

  // Fixes how many ticks each variable keeps. Run where the design activates,
  // as a history of one value is installed, before any variable is kept.
  void Install(std::int64_t depth);

  // The same, for a read inside a further sampled value function of the
  // operand: what is kept of each variable at a tick is what `inner` holds of
  // it `inner_back` of its own ticks before (LRM 16.9.3).
  void InstallThrough(
      std::int64_t depth, const SampledHistories& inner,
      std::int64_t inner_back);

  // Keeps the variable `whole` names, of type `type`, from here on, armed to
  // keep its value in the Preponed region, which is what each tick takes of it
  // (LRM 16.5.1). Run where the design activates, where that value is its
  // default sampled value, so every entry starts as that.
  void Keep(const ErasedReference& whole, const value::ValueType& type);
  template <value::LyraValue T>
  void Keep(const VariableRef<T>& whole) {
    Keep(whole.Erased(), value::TypeOfPart<T>());
  }

  // Records, at a tick of the clock, what each kept variable held in the
  // Preponed region of this time slot (LRM 16.5.1), or what the history it is
  // kept through holds of it. No read in this slot finds it, whichever region
  // it runs in (LRM 16.9.3).
  void Push();

  // What the part `reference` names held at the tick `back` ticks before this
  // time slot, counting from 1 for the most recent, laid out as that part is.
  // Asked before the design activates, by an initializer or what one calls,
  // it is the part's default sampled value.
  [[nodiscard]] auto At(
      const ErasedReference& reference, std::int64_t back) const -> const void*;
  template <value::LyraValue T>
  [[nodiscard]] auto At(
      const VariableRef<T>& reference, std::int64_t back) const -> const T& {
    return *static_cast<const T*>(At(reference.Erased(), back));
  }

 private:
  struct Kept {
    ErasedReference whole;
    const value::ValueType* type = nullptr;
    // A ring of the ticks, one more than a read reaches back.
    std::vector<value::AnyValue> entries;

    // What `whole` names now. A reference bound into a member is followed
    // through the member, as a wait on it is, since where the value of what the
    // member stands for is kept can move after the history was told of it.
    [[nodiscard]] auto NamedNow() const -> const ErasedReference&;
  };

  // What a tick takes of the variable `kept` names: its value in the Preponed
  // region of this time slot, or what the history this one is kept through
  // holds of it.
  [[nodiscard]] auto Settled(const Kept& kept) const -> const void*;

  // The variable the part `reference` names lies in.
  [[nodiscard]] auto KeptHolding(const ErasedReference& reference) const
      -> const Kept&;

  // What `kept` held `back` ticks before this time slot.
  [[nodiscard]] auto EntryOf(const Kept& kept, std::int64_t back) const
      -> const value::AnyValue&;

  // How many ticks back a read reaches.
  std::int64_t depth_ = 0;
  // Which entry of every ring is the most recent tick's, and the time slot of
  // that tick, none before any.
  std::size_t newest_ = 0;
  std::optional<SimTime> settled_in_;
  // The history this one is kept through, and how far back in it.
  const SampledHistories* inner_ = nullptr;
  std::int64_t inner_back_ = 0;
  std::vector<Kept> kept_;
};

}  // namespace lyra::runtime
