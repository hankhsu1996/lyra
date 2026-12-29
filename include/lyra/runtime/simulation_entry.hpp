#pragma once

#include <functional>
#include <string_view>

#include "lyra/runtime/hierarchy_segment.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/scope.hpp"

namespace lyra::runtime {

// The entry a design's root unit publishes for making its object, as a host
// reaches it: the owner every object takes -- none, for this one -- and the
// structural identity it carries. Both are the host's to supply, so an emitted
// program names the entry alone and never composes a runtime value of it.
// Services are reached from the constructed root (and every child it builds)
// through the thread-local `current_runtime()` the owning Runtime has already
// published on this thread, so nothing about the runtime crosses here.
using RootFactory = std::function<OwnedObject<Scope>(Scope*, HierarchySegment)>;

// The host program's design-simulation entry. Collects the LRM 21.6
// command-line plusarg tokens off `argv`, constructs the Runtime seeded with
// those tokens, asks `make` for the design's `$root`, which nothing declares
// and whose generated constructor elaborates the design, binds the built tree,
// and drives the scheduler to completion. Returns the simulation's exit code.
// Elaboration precedes the simulation (LRM 3.12), so a failure while the
// design is built or resolved is reported here and the run never starts;
// everything from time-zero initialization onward is the run's own.
//
// From here on a request for memory the host refuses ends the program where it
// was made: one line on the diagnostic channel, a failing exit status, and no
// `final` procedure, since whatever ran next could ask again.
//
// Run with `+lyra+licenses`, the program prints `notices` in place of a run:
// the notices of what it holds of others' work and of Lyra's, which only the
// build that made it knows, since a design's libraries are part of it.
//
// This is the entry the emitted `main` calls, and every host-boundary concern
// is behind it -- argv parsing, engine construction, the root's structural
// identity, bind, scheduler drive, exception mapping. That is what keeps an
// emitted program's whole contribution to what only it knows -- its root's
// entry and its notices -- so a future host concern (a seed flag, a waveform
// sink, a deadline, verbosity, signal handling) is added by editing runtime C++
// rather than by growing what the emitter writes.
auto RunDesignRoot(
    int argc, char** argv, const RootFactory& make, std::string_view notices)
    -> int;

// The same for the entry an emitted program names, a function of its own.
auto RunDesignRoot(
    int argc, char** argv, OwnedObject<Scope> (*make)(Scope*, HierarchySegment),
    std::string_view notices) -> int;

}  // namespace lyra::runtime
