#include "lyra/runtime/erased_value_families.hpp"

#include <utility>

#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/laid_out_storage.hpp"
#include "lyra/runtime/net.hpp"
#include "lyra/runtime/sampled_history.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/value_cell.hpp"
#include "lyra/runtime/value_storage_core.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/words_storage.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/value/integral_fwd.hpp"
#include "lyra/value/laid_out_value.hpp"
#include "lyra/value/wide.hpp"

namespace lyra::runtime {

namespace {

// A value domain the runtime gains is a holder type each family may need a
// compiled copy over, and nothing reports a family left without one: it
// compiles, and every unit that uses it compiles its own copy silently. This
// switch names every domain, so a domain added or removed stops the build here
// until the families have been looked at.
constexpr auto FamiliesCover(support::ValueDomain domain) -> bool {
  switch (domain) {
    case support::ValueDomain::kBit8:
    case support::ValueDomain::kBit16:
    case support::ValueDomain::kBit32:
    case support::ValueDomain::kBit64:
    case support::ValueDomain::kLogic8:
    case support::ValueDomain::kLogic16:
    case support::ValueDomain::kLogic32:
    case support::ValueDomain::kLogic64:
    case support::ValueDomain::kBitWide:
    case support::ValueDomain::kLogicWide:
    case support::ValueDomain::kWildcardIndex:
    case support::ValueDomain::kAny:
    case support::ValueDomain::kString:
    case support::ValueDomain::kBitVec:
    case support::ValueDomain::kReal:
    case support::ValueDomain::kShortReal:
    case support::ValueDomain::kUnmanagedRef:
    case support::ValueDomain::kLaidOut:
    case support::ValueDomain::kManagedRef:
      return true;
  }
  std::unreachable();
}
static_assert(FamiliesCover(support::ValueDomain::kLogicWide));

}  // namespace

template class Cell<WordsStorage<value::StateDomain::kTwoState>>;
template class Cell<WordsStorage<value::StateDomain::kFourState>>;
template class Cell<LaidOutStorage>;

template class TailCell<WordsStorage<value::StateDomain::kTwoState>>;
template class TailCell<WordsStorage<value::StateDomain::kFourState>>;
template class TailCell<LaidOutStorage>;

template class CellTakeovers<WordsStorage<value::StateDomain::kTwoState>>;
template class CellTakeovers<WordsStorage<value::StateDomain::kFourState>>;
template class CellTakeovers<LaidOutStorage>;

template class Takeovers<value::WideBitVector>;
template class Takeovers<value::WideLogicVector>;
template class Takeovers<value::LaidOutValue>;

template class SampledHistory<value::WideBitVector>;
template class SampledHistory<value::WideLogicVector>;
template class SampledHistory<value::LaidOutValue>;

template class ResolvedNet<value::WideLogicVector>;
template class ResolvedNet<value::LaidOutValue>;
template class UnresolvedNet<value::LaidOutValue>;

template class PartNetDriver<value::WideLogicVector>;
template class WholeNetDriver<value::WideLogicVector>;
template class WholeNetDriver<value::LaidOutValue>;
template class UnresolvedNetDriver<value::LaidOutValue>;

template class CompletionSlot<value::LaidOutValue>;

template class Coroutine<value::LaidOutValue>;

template class ValueStorageCore<value::BitVector<8>>;
template class ValueStorageCore<value::BitVector<16>>;
template class ValueStorageCore<value::BitVector<32>>;
template class ValueStorageCore<value::BitVector<64>>;
template class ValueStorageCore<value::LogicVector<8>>;
template class ValueStorageCore<value::LogicVector<16>>;
template class ValueStorageCore<value::LogicVector<32>>;
template class ValueStorageCore<value::LogicVector<64>>;

template class Cell<ValueStorageCore<value::BitVector<8>>>;
template class Cell<ValueStorageCore<value::BitVector<16>>>;
template class Cell<ValueStorageCore<value::BitVector<32>>>;
template class Cell<ValueStorageCore<value::BitVector<64>>>;
template class Cell<ValueStorageCore<value::LogicVector<8>>>;
template class Cell<ValueStorageCore<value::LogicVector<16>>>;
template class Cell<ValueStorageCore<value::LogicVector<32>>>;
template class Cell<ValueStorageCore<value::LogicVector<64>>>;

template class Var<value::BitVector<8>>;
template class Var<value::BitVector<16>>;
template class Var<value::BitVector<32>>;
template class Var<value::BitVector<64>>;
template class Var<value::LogicVector<8>>;
template class Var<value::LogicVector<16>>;
template class Var<value::LogicVector<32>>;
template class Var<value::LogicVector<64>>;

template class CellTakeovers<ValueStorageCore<value::BitVector<8>>>;
template class CellTakeovers<ValueStorageCore<value::BitVector<16>>>;
template class CellTakeovers<ValueStorageCore<value::BitVector<32>>>;
template class CellTakeovers<ValueStorageCore<value::BitVector<64>>>;
template class CellTakeovers<ValueStorageCore<value::LogicVector<8>>>;
template class CellTakeovers<ValueStorageCore<value::LogicVector<16>>>;
template class CellTakeovers<ValueStorageCore<value::LogicVector<32>>>;
template class CellTakeovers<ValueStorageCore<value::LogicVector<64>>>;

template class VariableRef<value::BitVector<8>>;
template class VariableRef<value::BitVector<16>>;
template class VariableRef<value::BitVector<32>>;
template class VariableRef<value::BitVector<64>>;
template class VariableRef<value::LogicVector<8>>;
template class VariableRef<value::LogicVector<16>>;
template class VariableRef<value::LogicVector<32>>;
template class VariableRef<value::LogicVector<64>>;

template class ScopedMutation<VariableRef<value::BitVector<8>>>;
template class ScopedMutation<VariableRef<value::BitVector<16>>>;
template class ScopedMutation<VariableRef<value::BitVector<32>>>;
template class ScopedMutation<VariableRef<value::BitVector<64>>>;
template class ScopedMutation<VariableRef<value::LogicVector<8>>>;
template class ScopedMutation<VariableRef<value::LogicVector<16>>>;
template class ScopedMutation<VariableRef<value::LogicVector<32>>>;
template class ScopedMutation<VariableRef<value::LogicVector<64>>>;

template class Takeovers<value::BitVector<8>>;
template class Takeovers<value::BitVector<16>>;
template class Takeovers<value::BitVector<32>>;
template class Takeovers<value::BitVector<64>>;
template class Takeovers<value::LogicVector<8>>;
template class Takeovers<value::LogicVector<16>>;
template class Takeovers<value::LogicVector<32>>;
template class Takeovers<value::LogicVector<64>>;

template class ValueCell<value::BitVector<8>>;
template class ValueCell<value::BitVector<16>>;
template class ValueCell<value::BitVector<32>>;
template class ValueCell<value::BitVector<64>>;
template class ValueCell<value::LogicVector<8>>;
template class ValueCell<value::LogicVector<16>>;
template class ValueCell<value::LogicVector<32>>;
template class ValueCell<value::LogicVector<64>>;

template class SampledHistory<value::BitVector<8>>;
template class SampledHistory<value::BitVector<16>>;
template class SampledHistory<value::BitVector<32>>;
template class SampledHistory<value::BitVector<64>>;
template class SampledHistory<value::LogicVector<8>>;
template class SampledHistory<value::LogicVector<16>>;
template class SampledHistory<value::LogicVector<32>>;
template class SampledHistory<value::LogicVector<64>>;

template class ResolvedNet<value::LogicVector<8>>;
template class ResolvedNet<value::LogicVector<16>>;
template class ResolvedNet<value::LogicVector<32>>;
template class ResolvedNet<value::LogicVector<64>>;

template class PartNetDriver<value::LogicVector<8>>;
template class PartNetDriver<value::LogicVector<16>>;
template class PartNetDriver<value::LogicVector<32>>;
template class PartNetDriver<value::LogicVector<64>>;

template class WholeNetDriver<value::LogicVector<8>>;
template class WholeNetDriver<value::LogicVector<16>>;
template class WholeNetDriver<value::LogicVector<32>>;
template class WholeNetDriver<value::LogicVector<64>>;

}  // namespace lyra::runtime
