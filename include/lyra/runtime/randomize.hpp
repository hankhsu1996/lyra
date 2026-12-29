#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <span>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/class_object.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/concepts.hpp"
#include "lyra/value/enumeration.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/library_value_types.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// A call of `randomize()` (LRM 18.6, 18.7, 18.11, 18.12) is the steps below,
// which the code calling it runs in order: begin; then state the description
// -- name the part each variable the call lists is, before anything is walked,
// walk the handles the call lists, reach the objects the handles name, declare
// the other variables the call lists, let the objects state their
// constraints, add those written with the call -- and end the statement,
// stating it again for as long as ending it takes a step; and finish. Beginning
// runs `pre_randomize()` on the object and answers the problem the call fills;
// reaching runs it, once, on every random object the call has joined (LRM
// 18.6.2); finishing lands the answer, runs `post_randomize()` where there was
// one, and answers 1 or 0 (LRM 18.6.1, 18.6.3).
//
// A class's `randomize()` draws from the object's own generator (LRM 18.14.3);
// `std::randomize()` from the running thread's (LRM 18.14.2) and always names
// the variables it chooses.
//
// `at` is where the design wrote the call. The problem keeps it, because a
// description is stated and solved over several entries of the library, and
// what fails under one of them binds that.
[[nodiscard]] auto RandomizeObject(
    ClassObject* object, RuntimeEffects& runtime, base::SourceLocation at)
    -> value::ObjectRef;
[[nodiscard]] auto RandomizeObjectListed(
    ClassObject* object, RuntimeEffects& runtime, base::SourceLocation at)
    -> value::ObjectRef;
[[nodiscard]] auto RandomizeScope(
    RuntimeEffects& runtime, base::SourceLocation at) -> value::ObjectRef;

// The part the walk is at is one the call lists, reached by a walk for its
// mode (LRM 18.11): every part within it is then chosen, whatever walk reaches
// it.
void RandomizeListPart(const value::ObjectRef& problem);
void RandomizeReachObjects(const value::ObjectRef& problem);
void RandomizeConstrain(const value::ObjectRef& problem);
[[nodiscard]] auto RandomizeFinish(const value::ObjectRef& problem)
    -> value::Int;

// A random variable walked by its own type's code (LRM 18.4): the call begins
// the walk on the whole variable, for what the walk is for -- declaring it
// random or randc, or only the bits of it a call lists, reaching the objects
// its handles name, or reaching the one part a `rand_mode()` call names (LRM
// 18.8) or a call lists -- and the type's code
// then names, part by part, each array and each value it holds, by a reference
// formed from the whole's as a write through it would form one, of the type a
// record names, entering each part before it and leaving it after: an
// element by its position, an entry of an associative array by its index, of
// the type a record names and of the kind that orders it (LRM 7.8), and a
// member of a structure by its place and whether it is declared `randc`, then
// the enumeration it is of, where it is of one. A structure enters a member
// that can hold no random handle only where the walk visits the values it
// reaches, which a walk reaching only the objects handles name does not. An
// array whose size stays as
// it is -- a fixed-size or an associative one -- is named before its
// elements as one, and one whose size the program chooses as the other. The
// library keeps what each part takes from those around it; the walk itself is
// the type's.
void RandomWalkDeclare(
    const value::ObjectRef& problem, const ErasedReference& whole,
    support::RandomQualifier declared);
void RandomWalkListBits(
    const value::ObjectRef& problem, std::int64_t first, std::int64_t width,
    const ErasedReference& whole, support::RandomQualifier declared);
void RandomWalkNested(
    const value::ObjectRef& problem, const ErasedReference& whole);
void RandomWalkMode(
    const value::ObjectRef& problem, const ErasedReference& whole);
void RandomWalkArray(
    const value::ObjectRef& problem, const ErasedReference& array);
void RandomWalkResizableArray(
    const value::ObjectRef& problem, const ErasedReference& array,
    const ArrayResizer& resize);
void RandomWalkEnter(const value::ObjectRef& problem, std::int64_t position);
void RandomWalkEnterEntry(
    const value::ObjectRef& problem, const void* index,
    const value::ValueType* index_type, std::int64_t kind);
void RandomWalkEnterMember(
    const value::ObjectRef& problem, std::int64_t member, bool cyclic);
void RandomWalkMembers(
    const value::ObjectRef& problem, const value::Enumeration& members);
[[nodiscard]] auto RandomWalkVisitsValues(const value::ObjectRef& problem)
    -> bool;
void RandomWalkLeave(const value::ObjectRef& problem);
void RandomWalkLeaf(
    const value::ObjectRef& problem, const ErasedReference& lent,
    const value::ValueType* type);
void RandomWalkEnd(const value::ObjectRef& problem);

// How the array the storage `whole` names, of type `type`, is counted and
// resized: its elements as far as the new count reaches stay, the rest grown
// at their default (LRM 7.5.1), written as an assignment to it is; and copied
// whole, the copy written back to put it back. The array is a dynamic array or
// a queue, made a count long by its type's own body: the one the record
// states, or, where the type is named, the one the type itself has.
[[nodiscard]] auto ResizeOf(
    const ErasedReference& whole, const value::ValueType& type) -> ArrayResizer;
template <value::LyraValue T>
[[nodiscard]] auto ResizeOf(
    const ErasedReference& whole, const value::ValueType& type)
    -> ArrayResizer {
  return ArrayResizer{
      .max_size = static_cast<const T*>(whole.storage)->MaxSize(),
      .count =
          [whole] { return static_cast<const T*>(whole.storage)->Count(); },
      .resize =
          [whole, &type](std::size_t count) {
            T resized = static_cast<const T*>(whole.storage)
                            ->Resized(
                                static_cast<std::int64_t>(count),
                                base::SourceLocation{});
            WriteLaidOutThrough(whole, type, &resized);
          },
      .snapshot = [whole, &type] -> std::function<void()> {
        auto now = std::make_shared<T>(*static_cast<const T*>(whole.storage));
        return [whole, &type, now] {
          WriteLaidOutThrough(whole, type, now.get());
        };
      }};
}

template <value::LyraValue T>
void RandomWalkArray(
    const value::ObjectRef& problem, const VariableRef<T>& array) {
  RandomWalkArray(problem, array.Erased());
}
template <value::LyraValue T>
void RandomWalkMode(
    const value::ObjectRef& problem, const VariableRef<T>& whole) {
  RandomWalkMode(problem, whole.Erased());
}
template <value::LyraValue T>
void RandomWalkResizableArray(
    const value::ObjectRef& problem, const VariableRef<T>& array,
    const value::ValueType* type) {
  RandomWalkResizableArray(
      problem, array.Erased(), ResizeOf<T>(array.Erased(), *type));
}
template <value::LyraValue T>
void RandomWalkLeaf(
    const value::ObjectRef& problem, const VariableRef<T>& part,
    const value::ValueType* type) {
  RandomWalkLeaf(problem, part.Erased(), type);
}

// What a call states, each through the problem it is handed: a random
// variable, by how the source declared it (LRM 18.4), which every object of
// the call declares before any states a constraint, and a variable the call
// lists, declared alike, cyclically where it is declared `randc` (LRM 18.11);
// and the objects a random handle reaches -- each a walk begun on the
// variable's reference, which the variable's own type's code then makes. A
// variable a constraint reads answers its term: the one declared there or,
// where none was, one not declared random (LRM 18.3). Whether one declared
// random is chosen is its owner's mode (LRM 18.8), unless the call lists what
// it chooses of the object or scope it is made on.
template <value::LyraValue T>
void ConstraintRand(
    const value::ObjectRef& problem, const VariableRef<T>& variable) {
  RandomWalkDeclare(
      problem, variable.Erased(), support::RandomQualifier::kRand);
}
template <value::LyraValue T>
void ConstraintRandc(
    const value::ObjectRef& problem, const VariableRef<T>& variable) {
  RandomWalkDeclare(
      problem, variable.Erased(), support::RandomQualifier::kRandc);
}
// The `width` bits of the integral variable `variable` names from bit `first`
// up, which the call lists, the variable's other bits held as they are.
template <value::LyraValue T>
void RandomizeListBits(
    const value::ObjectRef& problem, std::int64_t first, std::int64_t width,
    const VariableRef<T>& variable) {
  RandomWalkListBits(
      problem, first, width, variable.Erased(),
      support::RandomQualifier::kRand);
}
template <value::LyraValue T>
void RandomizeListBitsRandc(
    const value::ObjectRef& problem, std::int64_t first, std::int64_t width,
    const VariableRef<T>& variable) {
  RandomWalkListBits(
      problem, first, width, variable.Erased(),
      support::RandomQualifier::kRandc);
}
template <value::LyraValue T>
void RandomizeNested(
    const value::ObjectRef& problem, const VariableRef<T>& handle) {
  RandomWalkNested(problem, handle.Erased());
}

// The variable `variable` names is of an enumerated type, or an array of one,
// declaring `members` (LRM 18.5), stated before the variable is declared or
// listed.
void ConstraintMembersOf(
    const value::ObjectRef& problem, const ErasedReference& variable,
    const value::Enumeration& members);
template <value::LyraValue T>
void ConstraintMembers(
    const value::ObjectRef& problem, const VariableRef<T>& variable,
    const value::Enumeration& members) {
  ConstraintMembersOf(problem, variable.Erased(), members);
}

[[nodiscard]] auto ConstraintVariableErased(
    const value::ObjectRef& problem, const ErasedReference& variable,
    const void* value, const value::ValueType& type) -> std::int64_t;

template <value::LyraValue T>
[[nodiscard]] auto ConstraintVariable(
    const value::ObjectRef& problem, const VariableRef<T>& variable,
    const T& value) -> std::int64_t {
  return ConstraintVariableErased(
      problem, variable.Erased(), &value, value::LibraryTypeOf<T>());
}

// The term for the size of an array a constraint reads (LRM 18.5.7.1), the
// storage `array` names, holding `count` elements now.
[[nodiscard]] auto ConstraintArraySize(
    const value::ObjectRef& problem, const ErasedReference& array,
    std::int64_t count) -> std::int64_t;

template <value::LyraValue T>
[[nodiscard]] auto ConstraintArraySize(
    const value::ObjectRef& problem, const VariableRef<T>& array,
    std::int64_t count) -> std::int64_t {
  return ConstraintArraySize(problem, array.Erased(), count);
}

// Whether the size of the array `array` names is open in this statement, so
// that what it holds now is not what the answer gives it (LRM 18.4): an
// element is read where the size holds its position, as `holds` says, and a
// position past what it holds reads a value nothing constrains, past where
// `past storage` says the size reaches.
[[nodiscard]] auto ConstraintSizeOpen(
    const value::ObjectRef& problem, const ErasedReference& array) -> bool;
template <value::LyraValue T>
[[nodiscard]] auto ConstraintSizeOpen(
    const value::ObjectRef& problem, const VariableRef<T>& array) -> bool {
  return ConstraintSizeOpen(problem, array.Erased());
}
[[nodiscard]] auto ConstraintHolds(
    const value::ObjectRef& problem, const ErasedReference& array,
    std::int64_t position) -> std::int64_t;
template <value::LyraValue T>
[[nodiscard]] auto ConstraintHolds(
    const value::ObjectRef& problem, const VariableRef<T>& array,
    std::int64_t position) -> std::int64_t {
  return ConstraintHolds(problem, array.Erased(), position);
}
[[nodiscard]] auto ConstraintPastStorage(
    const value::ObjectRef& problem, const ErasedReference& array)
    -> std::int64_t;
template <value::LyraValue T>
[[nodiscard]] auto ConstraintPastStorage(
    const value::ObjectRef& problem, const VariableRef<T>& array)
    -> std::int64_t {
  return ConstraintPastStorage(problem, array.Erased());
}
// A value as wide as `like` that nothing chooses: what a position past the
// array's storage reads, and a reduction over an array whose size is open.
[[nodiscard]] auto ConstraintUnknown(
    const value::ObjectRef& p, std::int64_t like) -> std::int64_t;
// A `foreach` or a reduction over the array `array` names, whose size is open,
// is stated once its size is chosen and held (LRM 18.5.7.1); and the
// constraints of a `foreach` over it are stated between entering and leaving.
void ConstraintIterate(
    const value::ObjectRef& problem, const ErasedReference& array);
template <value::LyraValue T>
void ConstraintIterate(
    const value::ObjectRef& problem, const VariableRef<T>& array) {
  ConstraintIterate(problem, array.Erased());
}
void ConstraintEnterIteration(
    const value::ObjectRef& problem, const ErasedReference& array);
template <value::LyraValue T>
void ConstraintEnterIteration(
    const value::ObjectRef& problem, const VariableRef<T>& array) {
  ConstraintEnterIteration(problem, array.Erased());
}
void ConstraintLeaveIteration(const value::ObjectRef& problem);
// The constraints stated between entering and leaving are of the answers that
// give `term` the value of `value`.
void ConstraintEnterAssumption(
    const value::ObjectRef& problem, std::int64_t term, std::int64_t value);
void ConstraintLeaveAssumption(const value::ObjectRef& problem);
// Whether reading an element the array `array` names does not hold is an
// evaluation error (LRM 18.5.12).
[[nodiscard]] auto ConstraintPastEndFails(
    const value::ObjectRef& problem, const ErasedReference& array) -> bool;
template <value::LyraValue T>
[[nodiscard]] auto ConstraintPastEndFails(
    const value::ObjectRef& problem, const VariableRef<T>& array) -> bool {
  return ConstraintPastEndFails(problem, array.Erased());
}

// The terms with no value (LRM 18.5.12): a member read or a method called
// through a null handle, a component read through a null virtual interface, an
// element a random array does not hold, and a member of a tagged union its tag
// does not name (LRM 11.9), each an evaluation error where the operation was
// written, and the virtual interface's one that ends the run (LRM 25.9).
[[nodiscard]] auto ConstraintNoObject(
    const value::ObjectRef& p, base::SourceLocation at) -> std::int64_t;
[[nodiscard]] auto ConstraintNoInterface(
    const value::ObjectRef& p, base::SourceLocation at) -> std::int64_t;
[[nodiscard]] auto ConstraintNoElement(
    const value::ObjectRef& p, base::SourceLocation at) -> std::int64_t;
[[nodiscard]] auto ConstraintWrongTag(
    const value::ObjectRef& p, base::SourceLocation at) -> std::int64_t;

// Ends a statement of the description, answering whether the call takes a
// step and states it again: grows an array the constraints read past, or
// chooses and holds what a computed value reads (LRM 18.5.11), a size an
// iteration waits for (LRM 18.5.7.1), or an answer's size past what its array
// holds; otherwise draws the answer.
[[nodiscard]] auto RandomizeNextStep(const value::ObjectRef& problem) -> bool;
// A value the program computes from random variables where a constraint is
// evaluated, the answer of a function the program declares among them (LRM
// 18.5.11): begun, and the term of each random variable it reads, or of another
// such value it is reached through, named to it; whether all it reads is
// chosen, so that it is computed; and the term standing for it, `width` bits
// wide, until it is.
[[nodiscard]] auto ConstraintComputation(const value::ObjectRef& p)
    -> std::int64_t;
void ConstraintComputationReads(
    const value::ObjectRef& p, std::int64_t computation, std::int64_t term);
[[nodiscard]] auto ConstraintComputationReady(
    const value::ObjectRef& p, std::int64_t computation) -> bool;
[[nodiscard]] auto ConstraintComputationUnknown(
    const value::ObjectRef& p, std::int64_t computation, std::int64_t width)
    -> std::int64_t;
// Whether `term` has a value that reads no such value still to be computed,
// and, where it does not, what a name gives, `width` bits wide, whose part
// follows from it.
[[nodiscard]] auto ConstraintKnown(const value::ObjectRef& p, std::int64_t term)
    -> bool;
[[nodiscard]] auto ConstraintUnnamedPart(
    const value::ObjectRef& p, std::int64_t why, std::int64_t width)
    -> std::int64_t;

[[nodiscard]] auto ConstraintConstantErased(
    const value::ObjectRef& problem, const void* value,
    const value::ValueType& type) -> std::int64_t;
template <value::LyraValue T>
[[nodiscard]] auto ConstraintConstant(
    const value::ObjectRef& problem, const T& value) -> std::int64_t {
  return ConstraintConstantErased(problem, &value, value::LibraryTypeOf<T>());
}

// Whether a constraint block of the object is on (LRM 18.9); a static block's
// mode is the class's, named by a key that names the block and the class that
// introduced it.
[[nodiscard]] auto ConstraintBlockEnabled(
    GcObject* self, const value::String& name) -> bool;
[[nodiscard]] auto StaticConstraintBlockEnabled(const value::String& key)
    -> bool;

// The operations over terms, each a function of the problem.
[[nodiscard]] auto ConstraintNegate(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t;
[[nodiscard]] auto ConstraintBitwiseNot(
    const value::ObjectRef& p, std::int64_t a) -> std::int64_t;
[[nodiscard]] auto ConstraintReduceAnd(
    const value::ObjectRef& p, std::int64_t a) -> std::int64_t;
[[nodiscard]] auto ConstraintReduceOr(const value::ObjectRef& p, std::int64_t a)
    -> std::int64_t;
[[nodiscard]] auto ConstraintReduceXor(
    const value::ObjectRef& p, std::int64_t a) -> std::int64_t;
[[nodiscard]] auto ConstraintCountOnes(
    const value::ObjectRef& p, std::int64_t a) -> std::int64_t;
[[nodiscard]] auto ConstraintCeilingLog2(
    const value::ObjectRef& p, std::int64_t a) -> std::int64_t;
[[nodiscard]] auto ConstraintLogicalNot(
    const value::ObjectRef& p, std::int64_t a) -> std::int64_t;
[[nodiscard]] auto ConstraintAdd(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintSubtract(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintMultiply(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintDivide(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t;
[[nodiscard]] auto ConstraintRemainder(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t;
[[nodiscard]] auto ConstraintBitwiseAnd(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintBitwiseOr(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintBitwiseXor(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintShiftLeft(
    const value::ObjectRef& p, std::int64_t a, std::int64_t amount)
    -> std::int64_t;
[[nodiscard]] auto ConstraintShiftRight(
    const value::ObjectRef& p, std::int64_t a, std::int64_t amount,
    bool arithmetic) -> std::int64_t;
[[nodiscard]] auto ConstraintEqual(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintLess(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t;
[[nodiscard]] auto ConstraintLogicalAnd(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintLogicalOr(
    const value::ObjectRef& p, std::int64_t a, std::int64_t b) -> std::int64_t;
[[nodiscard]] auto ConstraintConcatenate(
    const value::ObjectRef& p, std::int64_t high, std::int64_t low)
    -> std::int64_t;
[[nodiscard]] auto ConstraintSelect(
    const value::ObjectRef& p, std::int64_t condition, std::int64_t then_term,
    std::int64_t else_term) -> std::int64_t;
[[nodiscard]] auto ConstraintResize(
    const value::ObjectRef& p, std::int64_t a, std::int64_t width,
    bool sign_extend) -> std::int64_t;
[[nodiscard]] auto ConstraintSlice(
    const value::ObjectRef& p, std::int64_t a, std::int64_t position,
    std::int64_t width) -> std::int64_t;
[[nodiscard]] auto ConstraintReverseBlocks(
    const value::ObjectRef& p, std::int64_t a, std::int64_t block)
    -> std::int64_t;
[[nodiscard]] auto ConstraintMembership(
    const value::ObjectRef& p, std::int64_t of) -> std::int64_t;
void ConstraintMembershipValue(
    const value::ObjectRef& p, std::int64_t membership, std::int64_t value,
    std::int64_t present);
[[nodiscard]] auto ConstraintMembershipHolds(
    const value::ObjectRef& p, std::int64_t membership) -> std::int64_t;

// Whether the call chooses some bit of `term`, and the value of a term it
// chooses none of (LRM 18.4).
[[nodiscard]] auto ConstraintChooses(
    const value::ObjectRef& p, std::int64_t term) -> bool;
[[nodiscard]] auto ConstraintHeldValue(
    const value::ObjectRef& p, std::int64_t term) -> std::int64_t;

// A primary an ordering, a `disable soft` or a soft constraint's own text
// names (LRM 18.5.9, 18.5.13.2), answered as which one it is: the `count` bits
// from bit `first` of the storage `storage` names, lying in the random
// variable `declared` names; the size of the array `array` names, or each
// element it holds; every part of `declared`; or no part, for a name reached
// through a null handle. A position the primary is reached by that the call
// chooses makes it a part the call places.
[[nodiscard]] auto ConstraintPrimaryBitsErased(
    const value::ObjectRef& p, std::int64_t first, std::int64_t count,
    const ErasedReference& declared, const ErasedReference& storage)
    -> std::int64_t;
template <value::LyraValue D, value::LyraValue S>
[[nodiscard]] auto ConstraintPrimaryBits(
    const value::ObjectRef& p, std::int64_t first, std::int64_t count,
    const VariableRef<D>& declared, const VariableRef<S>& storage)
    -> std::int64_t {
  return ConstraintPrimaryBitsErased(
      p, first, count, declared.Erased(), storage.Erased());
}
[[nodiscard]] auto ConstraintPrimarySizeErased(
    const value::ObjectRef& p, const ErasedReference& declared,
    const ErasedReference& array) -> std::int64_t;
template <value::LyraValue D, value::LyraValue A>
[[nodiscard]] auto ConstraintPrimarySize(
    const value::ObjectRef& p, const VariableRef<D>& declared,
    const VariableRef<A>& array) -> std::int64_t {
  return ConstraintPrimarySizeErased(p, declared.Erased(), array.Erased());
}
[[nodiscard]] auto ConstraintPrimaryElementsErased(
    const value::ObjectRef& p, const ErasedReference& declared,
    const ErasedReference& array) -> std::int64_t;
template <value::LyraValue D, value::LyraValue A>
[[nodiscard]] auto ConstraintPrimaryElements(
    const value::ObjectRef& p, const VariableRef<D>& declared,
    const VariableRef<A>& array) -> std::int64_t {
  return ConstraintPrimaryElementsErased(p, declared.Erased(), array.Erased());
}
[[nodiscard]] auto ConstraintPrimaryEveryPartErased(
    const value::ObjectRef& p, const ErasedReference& declared) -> std::int64_t;
template <value::LyraValue D>
[[nodiscard]] auto ConstraintPrimaryEveryPart(
    const value::ObjectRef& p, const VariableRef<D>& declared) -> std::int64_t {
  return ConstraintPrimaryEveryPartErased(p, declared.Erased());
}
[[nodiscard]] auto ConstraintPrimaryNoPart(const value::ObjectRef& p)
    -> std::int64_t;
[[nodiscard]] auto ConstraintPrimaryPlacedBy(
    const value::ObjectRef& p, std::int64_t position) -> std::int64_t;
void ConstraintPrimaryMayBe(
    const value::ObjectRef& p, std::int64_t placed, std::int64_t part);

// Whether the constraints under the guard `guard` are stated (LRM 18.5.12).
[[nodiscard]] auto ConstraintAdmits(
    const value::ObjectRef& p, std::int64_t guard) -> bool;
// Whether the description holds the term `term` at the truth `truth`, and
// whether the condition `condition` leaves out what it selects where it holds
// `truth` (LRM 11.4.11, 18.5.12).
[[nodiscard]] auto ConstraintHeldAs(
    const value::ObjectRef& p, std::int64_t term, bool truth) -> bool;
[[nodiscard]] auto ConstraintUnselected(
    const value::ObjectRef& p, std::int64_t condition, bool truth) -> bool;
void ConstraintRequire(const value::ObjectRef& p, std::int64_t condition);
// A soft constraint whose own text names the primaries `named`.
void ConstraintPrefer(
    const value::ObjectRef& p, std::int64_t condition,
    std::span<const std::int64_t> named);
void ConstraintDisableSoft(
    const value::ObjectRef& p, std::int64_t target, std::int64_t guard);
void ConstraintSolveBefore(
    const value::ObjectRef& p, std::int64_t before, std::int64_t after);
[[nodiscard]] auto ConstraintDistribution(
    const value::ObjectRef& p, std::int64_t subject, bool is_signed)
    -> std::int64_t;
void ConstraintDistributionItem(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t low,
    std::int64_t high, std::int64_t weight, bool per_value);
void ConstraintDistributionDefault(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t weight);
void ConstraintDistributionRequire(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t guard);
// A soft distribution, whose own text names the primaries `named`.
void ConstraintDistributionPrefer(
    const value::ObjectRef& p, std::int64_t distribution, std::int64_t guard,
    std::span<const std::int64_t> named);
[[nodiscard]] auto ConstraintUniqueSet(const value::ObjectRef& p)
    -> std::int64_t;
void ConstraintUniqueMember(
    const value::ObjectRef& p, std::int64_t set, std::int64_t term,
    std::int64_t present);
void ConstraintUniqueRequire(
    const value::ObjectRef& p, std::int64_t set, std::int64_t guard);

// LRM 18.8: beginning a `rand_mode()` written at `at` answers the problem a
// mode walk then names its variable in; the mode of the part that walk has
// reached, and every random variable of an object at once. Whether to switch it
// on is the truth of the bit the source passed.
[[nodiscard]] auto RandModeBegin(
    RuntimeEffects& runtime, base::SourceLocation at) -> value::ObjectRef;
void RandModeSet(const value::ObjectRef& problem, bool on);
[[nodiscard]] auto RandModeGet(const value::ObjectRef& problem) -> value::Int;
void ObjectRandModeSet(GcObject* object, bool on);

// LRM 18.9: a block's mode, by its name on the object, and every block of an
// object at once; a static block's by its key.
void ConstraintModeSet(GcObject* object, const value::String& name, bool on);
[[nodiscard]] auto ConstraintModeGet(
    GcObject* object, const value::String& name) -> value::Int;
void ObjectConstraintModeSet(GcObject* object, bool on);
void StaticConstraintModeSet(const value::String& key, bool on);
[[nodiscard]] auto StaticConstraintModeGet(const value::String& key)
    -> value::Int;

}  // namespace lyra::runtime
