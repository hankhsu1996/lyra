#pragma once

namespace lyra::lir {

struct CompilationUnit;

// Checks what a unit's LIR claims about its storage and its control, and throws
// InternalError where a claim does not hold: a load, store or address-of whose
// place and value disagree about what the storage holds, a value put into
// storage that already holds one or where nothing is made, a union tagged in
// storage that already holds one, a cast between two integral values whose
// types differ, a constant stated at a type it is no value of, an operator over
// values of two types, a branch on something other than a machine boolean, a
// switch on something other than a machine integer or naming one value twice, a
// union built or tagged holding a member its type lacks, a tag read of what is
// no tagged union, a suspension or a completion with a departure outside a
// coroutine body, a block reached only by unwinding that can be left another
// way, and unwinding let out of a function declared not to. A failure is a
// compiler-bug invariant, not a user diagnostic. Every unit is checked before a
// backend reads it.
void Verify(const CompilationUnit& unit);

// Checks, on every way control can take through each body, that a local whose
// bytes come into use is named only while they are in use, itself or through a
// value lying in them, that a value lying in bytes of its own is named only
// where it was made, that those bytes go out of use once on every way that does
// not unwind out of the body, and that one begun is begun once, ended once, and
// there on no way out of the body (LRM 6.21).
// Throws InternalError as `Verify` does, which has passed the unit already.
//
// What each instruction states says nothing about the way to it, so this walks
// whole bodies, and is made where a run asks for every check, as rustc's MIR
// lint asks the same of `StorageLive` and `StorageDead` only under
// `-Zlint-mir`.
void VerifyStorage(const CompilationUnit& unit);

}  // namespace lyra::lir
