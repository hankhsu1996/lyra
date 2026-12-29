#pragma once

#include <cstdint>
#include <string_view>

namespace lyra::support {

// A body the library calls on an object of a class extending one of its
// classes, which it finds through the object's definition: what a scope
// connects the interface ports of the instances it holds to (LRM 25.3), each
// before anything reaches through it; the three phases the runtime drives every
// scope through, in the order it enters them -- every route and alias is bound,
// then every cell takes the value its declaration gives it (LRM 10.5), then
// every process is created (LRM 9.2); what `randomize()` asks of every source
// class (LRM 18.6): the random variables it declares, the constraints it
// states, the random objects its handles reach, and the hooks before and after
// (LRM 18.6.2); a shallow copy of an object (LRM 8.12), an object of its class
// made with no constructor run; and keeping what each property a class's bodies
// read the sampled value of holds before the first write of a time slot changes
// it (LRM 16.5.1).
enum class LibraryCallback : std::uint8_t {
  kScopeBindChildPorts,
  kScopeResolve,
  kScopeInitialize,
  kScopeCreateProcesses,
  kClassRandVariables,
  kClassConstrain,
  kClassRandObjects,
  kClassPreRandomize,
  kClassPostRandomize,
  kClassClone,
  kClassKeepSampled,
};

// The name a body answering it is spelled with. Every one starts with `sv_`,
// which a name the source writes never does once it reaches C++, so no
// subroutine of a design can answer one by having its name.
auto LibraryCallbackName(LibraryCallback callback) -> std::string_view;

}  // namespace lyra::support
