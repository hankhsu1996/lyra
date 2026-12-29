#include "lyra/runtime/value_families.hpp"

#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/no_destructor.hpp"
#include "lyra/runtime/sampled_history.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/value_cell.hpp"
#include "lyra/runtime/value_storage_core.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/tuple.hpp"
#include "lyra/value/unmanaged_ref.hpp"

namespace lyra::runtime {

template class ValueStorageCore<value::String>;
template class ValueStorageCore<value::Real>;
template class ValueStorageCore<value::ShortReal>;
template class ValueStorageCore<value::UnmanagedRef>;
template class ValueStorageCore<value::ObjectRef>;

template class Cell<ValueStorageCore<value::String>>;
template class Cell<ValueStorageCore<value::Real>>;
template class Cell<ValueStorageCore<value::ShortReal>>;
template class Cell<ValueStorageCore<value::UnmanagedRef>>;
template class Cell<ValueStorageCore<value::ObjectRef>>;

template class Var<value::String>;
template class Var<value::Real>;
template class Var<value::ShortReal>;
template class Var<value::UnmanagedRef>;
template class Var<value::ObjectRef>;

template union NoDestructor<Var<value::String>>;
template union NoDestructor<Var<value::Real>>;
template union NoDestructor<Var<value::ShortReal>>;
template union NoDestructor<Var<value::UnmanagedRef>>;
template union NoDestructor<Var<value::ObjectRef>>;

template class CellTakeovers<ValueStorageCore<value::String>>;
template class CellTakeovers<ValueStorageCore<value::Real>>;
template class CellTakeovers<ValueStorageCore<value::ShortReal>>;
template class CellTakeovers<ValueStorageCore<value::ObjectRef>>;

template class ScopedMutation<VariableRef<value::String>>;
template class ScopedMutation<VariableRef<value::Real>>;
template class ScopedMutation<VariableRef<value::ShortReal>>;
template class ScopedMutation<VariableRef<value::UnmanagedRef>>;
template class ScopedMutation<VariableRef<value::ObjectRef>>;

template class Takeovers<value::String>;
template class Takeovers<value::Real>;
template class Takeovers<value::ShortReal>;
template class Takeovers<value::UnmanagedRef>;
template class Takeovers<value::ObjectRef>;

template class ValueCell<value::String>;
template class ValueCell<value::Real>;
template class ValueCell<value::ShortReal>;
template class ValueCell<value::UnmanagedRef>;
template class ValueCell<value::ObjectRef>;

template class SampledHistory<value::String>;
template class SampledHistory<value::Real>;
template class SampledHistory<value::ShortReal>;
template class SampledHistory<value::UnmanagedRef>;
template class SampledHistory<value::ObjectRef>;

template class CompletionSlot<value::String>;
template class CompletionSlot<value::Real>;
template class CompletionSlot<value::ShortReal>;
template class CompletionSlot<value::UnmanagedRef>;
template class CompletionSlot<value::ObjectRef>;
template class CompletionSlot<value::Tuple<>>;

template class Coroutine<void>;
template class Coroutine<value::String>;
template class Coroutine<value::Real>;
template class Coroutine<value::ShortReal>;
template class Coroutine<value::UnmanagedRef>;
template class Coroutine<value::ObjectRef>;
template class Coroutine<value::Tuple<>>;

template auto Coroutine<void>::promise_type::await_transform(
    const Coroutine<value::Tuple<>>&)
    -> Coroutine<value::Tuple<>>::EnableAwaiter;
template auto Coroutine<value::Tuple<>>::promise_type::await_transform(
    const Coroutine<value::Tuple<>>&)
    -> Coroutine<value::Tuple<>>::EnableAwaiter;

}  // namespace lyra::runtime
