#include "lyra/runtime/closure.hpp"

#include "lyra/support/callable_bounds.hpp"

namespace lyra::runtime {

void EndClosure::operator()(ClosureValue* closure) const noexcept {
  closure->End();
  ::operator delete(closure);
}

ClosureValue::ClosureValue(const ClosureCommonEntries* vtable)
    : vtable_(vtable) {
}

void ClosureValue::End() {
  if (vtable_->end != nullptr) {
    vtable_->end(this);
  }
}

template ClosureValue::ClosureValue(
    const ClosureVTable<support::EffectSignature>* vtable);
template ClosureValue::ClosureValue(
    const ClosureVTable<support::ConditionSignature>* vtable);
template ClosureValue::ClosureValue(
    const ClosureVTable<support::WatchSignature>* vtable);
template class OwnedClosure<support::EffectSignature>;
template class OwnedClosure<support::ConditionSignature>;
template class OwnedClosure<support::WatchSignature>;

}  // namespace lyra::runtime
