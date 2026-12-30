#pragma once

#include <cstdint>

namespace lyra::support {

// When a write a body makes lands: as the body runs, or as the update a
// nonblocking assignment schedules, in a region of its own (LRM 4.4.2.4,
// 10.4.2). Shared vocabulary: the compiler states it of each part a body
// writes, and the run reads it to decide what the write means to the report
// it is collecting.
enum class WriteLands : std::uint8_t { kAsTheBodyRuns, kInTheNbaRegion };

// How much of the part it names a write reaches: all of it, or somewhere
// inside it -- past its longest static prefix into a value whose parts only a
// select states, at an index the body computes.
enum class WriteReach : std::uint8_t { kWhole, kSomewhereInside };

// Where a location starts: at the object the body runs on, or at an address
// the program holds before it runs -- a variable of a namespace, a static
// property of a class no instance declares -- which may be no address at all,
// for a body run on nothing.
enum class LocationBase : std::uint8_t { kObject, kAddress };

// One step from an address to the next, as a debugger steps a location
// expression: on by a number of bytes (DWARF's `DW_OP_plus_uconst`, which
// LLVM's own API calls an offset), to the pointer held there
// (`DW_OP_deref`), or to what the library keeps for the run-time class (LRM
// 6.22, 8.25) the address is -- the object holding its static properties, the
// instance at a position among those it is applied to, the run-time class at
// a position among those its bodies name, the cell of the static property at a
// position among those of the classes with none they name, or the run-time
// class of the class of its lineage at a depth.
enum class LocationOpKind : std::uint8_t {
  kOffset,
  kDeref,
  kRunTimeClassStatics,
  kRunTimeClassInstance,
  kRunTimeClassResolvedClass,
  kRunTimeClassResolvedStatic,
  kRunTimeClassPrimarySuper,
};

// A position a part path or a run of positions names: a number fixed by the
// text, or a value the object the body runs on was constructed with, read from
// where that object holds it.
enum class PositionKind : std::uint8_t { kConstant, kField };

// How a call names what its callee accesses: outright, or, where which body
// runs is the object's to say, by the callee's position among the methods the
// scope class of the instance it is called on introduces, or among the methods
// of an interface class the object's class implements; or, where the calling
// code's run-time class says which, by its position among the methods that
// resolves.
enum class CalleeKind : std::uint8_t {
  kNamed,
  kPublished,
  kThroughInterface,
  kResolved
};

}  // namespace lyra::support
