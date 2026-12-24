#pragma once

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

// The storage families over the value types no design shapes: a string, the two
// reals, a reference owning nothing, a class handle, and the empty product a
// body completes with when it produces nothing. Every design holds values of
// these same types, so a family over one is a family the library can state in
// full, and each declaration below says the library has already compiled it: a
// unit that uses it refers to that copy instead of compiling its own, which
// every unit would otherwise do for every family member it touches, leaving the
// linker to discard all but one. A value type composed from a design's own
// declarations -- an integral type, an array, a structure -- is not here: a
// unit compiled with the design's types compiles the families over them itself.
//
// A declaration here does not reach a constructor or destructor defaulted where
// it is declared, which a unit defines itself wherever it constructs one; that
// is why the families a unit holds default theirs outside the class. What each
// declaration needs in return is the matching definition in the library -- in
// this header's own source file, or for a reference in the bound members'
// own, where the members a reference takes a part over with are defined -- and
// a family member used but not defined there is a link error rather than a
// silent copy per unit.
//
// A unit calls a member of these by the name its own compiler gives it, and the
// library's is another compiler's. A constraint on the member is part of that
// name to some compilers and not to others, so no member a unit calls carries
// one.

extern template class ValueStorageCore<value::String>;
extern template class ValueStorageCore<value::Real>;
extern template class ValueStorageCore<value::ShortReal>;
extern template class ValueStorageCore<value::UnmanagedRef>;
extern template class ValueStorageCore<value::ObjectRef>;

extern template class Cell<ValueStorageCore<value::String>>;
extern template class Cell<ValueStorageCore<value::Real>>;
extern template class Cell<ValueStorageCore<value::ShortReal>>;
extern template class Cell<ValueStorageCore<value::UnmanagedRef>>;
extern template class Cell<ValueStorageCore<value::ObjectRef>>;

extern template class Var<value::String>;
extern template class Var<value::Real>;
extern template class Var<value::ShortReal>;
extern template class Var<value::UnmanagedRef>;
extern template class Var<value::ObjectRef>;

// What a variable of static storage duration is declared as.
extern template union NoDestructor<Var<value::String>>;
extern template union NoDestructor<Var<value::Real>>;
extern template union NoDestructor<Var<value::ShortReal>>;
extern template union NoDestructor<Var<value::UnmanagedRef>>;
extern template union NoDestructor<Var<value::ObjectRef>>;

extern template class CellTakeovers<ValueStorageCore<value::String>>;
extern template class CellTakeovers<ValueStorageCore<value::Real>>;
extern template class CellTakeovers<ValueStorageCore<value::ShortReal>>;
extern template class CellTakeovers<ValueStorageCore<value::ObjectRef>>;

extern template class VariableRef<value::String>;
extern template class VariableRef<value::Real>;
extern template class VariableRef<value::ShortReal>;
extern template class VariableRef<value::UnmanagedRef>;
extern template class VariableRef<value::ObjectRef>;

extern template class ScopedMutation<VariableRef<value::String>>;
extern template class ScopedMutation<VariableRef<value::Real>>;
extern template class ScopedMutation<VariableRef<value::ShortReal>>;
extern template class ScopedMutation<VariableRef<value::UnmanagedRef>>;
extern template class ScopedMutation<VariableRef<value::ObjectRef>>;

extern template class Takeovers<value::String>;
extern template class Takeovers<value::Real>;
extern template class Takeovers<value::ShortReal>;
extern template class Takeovers<value::UnmanagedRef>;
extern template class Takeovers<value::ObjectRef>;

extern template class ValueCell<value::String>;
extern template class ValueCell<value::Real>;
extern template class ValueCell<value::ShortReal>;
extern template class ValueCell<value::UnmanagedRef>;
extern template class ValueCell<value::ObjectRef>;

extern template class SampledHistory<value::String>;
extern template class SampledHistory<value::Real>;
extern template class SampledHistory<value::ShortReal>;
extern template class SampledHistory<value::UnmanagedRef>;
extern template class SampledHistory<value::ObjectRef>;

// A body completes with nothing or with a value, so the frame's own bookkeeping
// is on this list too, and the slot its outcome settles in. What stays the
// unit's is the frame the body compiles to, which is the design's own code.
extern template class CompletionSlot<value::String>;
extern template class CompletionSlot<value::Real>;
extern template class CompletionSlot<value::ShortReal>;
extern template class CompletionSlot<value::UnmanagedRef>;
extern template class CompletionSlot<value::ObjectRef>;
extern template class CompletionSlot<value::Tuple<>>;

extern template class Coroutine<void>;
extern template class Coroutine<value::String>;
extern template class Coroutine<value::Real>;
extern template class Coroutine<value::ShortReal>;
extern template class Coroutine<value::UnmanagedRef>;
extern template class Coroutine<value::ObjectRef>;
extern template class Coroutine<value::Tuple<>>;

// Enabling a task is templated on the task's family as well as the enabling
// frame's, which the statement of a class does not reach (C++ [temp.explicit]),
// so each pair of families on this list that a design can join is stated too.
// A frame that enables a task completes with nothing, as a process body or a
// fork branch does, or with its outputs, as a task does; a task with none is
// the one whose family is the library's.
extern template auto Coroutine<void>::promise_type::await_transform(
    const Coroutine<value::Tuple<>>&)
    -> Coroutine<value::Tuple<>>::EnableAwaiter;
extern template auto Coroutine<value::Tuple<>>::promise_type::await_transform(
    const Coroutine<value::Tuple<>>&)
    -> Coroutine<value::Tuple<>>::EnableAwaiter;

// What a write keeps of the part it lands on.
extern template class WriteOriginal<value::String>;
extern template class WriteOriginal<value::Real>;
extern template class WriteOriginal<value::ShortReal>;
extern template class WriteOriginal<value::UnmanagedRef>;
extern template class WriteOriginal<value::ObjectRef>;

}  // namespace lyra::runtime
