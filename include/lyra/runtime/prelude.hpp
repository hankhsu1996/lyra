#pragma once

// Umbrella header naming everything an emitted project may use, and the one
// header emitted code includes. It is also what the precompiled header
// pre-parses, so the set the PCH covers and the set the emit pulls in are the
// same set by construction rather than by two lists agreeing -- a header
// reachable from the emit but absent from the PCH would be re-parsed once per
// compiled design, and nothing would report it. Listing a header the emit does
// not use is harmless: its parse cost is paid once, when the PCH is built.
// Per-line `IWYU pragma: keep` marks the file's intent so include-cleaner
// tools do not flag the umbrella as having unused includes.

#include <version>  // IWYU pragma: keep

// Checked first, so a compiler whose library predates what the runtime uses
// stops on this rather than on the first header it lacks, or on a link naming
// a symbol it lacks. 13 is the release that brought <format>, and 13.2 the
// first whose library defines the stream initializer the runtime names.
// `__GLIBCXX__` is the date of the library's sources, so within release 13 it
// admits 13.2 and a snapshot of the 13 branch taken the day after GCC's fix for
// PR libstdc++/108969 entered it (2023-05-04), and refuses 13.1.0.
#if defined(__GLIBCXX__) &&   \
    (_GLIBCXX_RELEASE < 13 || \
     (_GLIBCXX_RELEASE == 13 && __GLIBCXX__ < 20230505))
#error "a program Lyra builds needs libstdc++ 13.2 or newer"
#endif

#include <array>       // IWYU pragma: keep
#include <cmath>       // IWYU pragma: keep
#include <cstdint>     // IWYU pragma: keep
#include <functional>  // IWYU pragma: keep
#include <memory>      // IWYU pragma: keep
#include <span>        // IWYU pragma: keep
#include <stdexcept>   // IWYU pragma: keep
#include <string>      // IWYU pragma: keep
#include <vector>      // IWYU pragma: keep

#include "lyra/runtime/access_report.hpp"           // IWYU pragma: keep
#include "lyra/runtime/ambient_run_context.hpp"     // IWYU pragma: keep
#include "lyra/runtime/any.hpp"                     // IWYU pragma: keep
#include "lyra/runtime/bound_members.hpp"           // IWYU pragma: keep
#include "lyra/runtime/class_definition.hpp"        // IWYU pragma: keep
#include "lyra/runtime/class_object.hpp"            // IWYU pragma: keep
#include "lyra/runtime/construction_table.hpp"      // IWYU pragma: keep
#include "lyra/runtime/coroutine.hpp"               // IWYU pragma: keep
#include "lyra/runtime/delay.hpp"                   // IWYU pragma: keep
#include "lyra/runtime/design.hpp"                  // IWYU pragma: keep
#include "lyra/runtime/diagnostic.hpp"              // IWYU pragma: keep
#include "lyra/runtime/distribution.hpp"            // IWYU pragma: keep
#include "lyra/runtime/dpi_context.hpp"             // IWYU pragma: keep
#include "lyra/runtime/evaluation_table.hpp"        // IWYU pragma: keep
#include "lyra/runtime/event_order.hpp"             // IWYU pragma: keep
#include "lyra/runtime/file_table.hpp"              // IWYU pragma: keep
#include "lyra/runtime/finish.hpp"                  // IWYU pragma: keep
#include "lyra/runtime/foreign_execution.hpp"       // IWYU pragma: keep
#include "lyra/runtime/fork.hpp"                    // IWYU pragma: keep
#include "lyra/runtime/hierarchy_segment.hpp"       // IWYU pragma: keep
#include "lyra/runtime/host_command.hpp"            // IWYU pragma: keep
#include "lyra/runtime/job_queue.hpp"               // IWYU pragma: keep
#include "lyra/runtime/loop_blocks.hpp"             // IWYU pragma: keep
#include "lyra/runtime/named_region.hpp"            // IWYU pragma: keep
#include "lyra/runtime/net.hpp"                     // IWYU pragma: keep
#include "lyra/runtime/no_destructor.hpp"           // IWYU pragma: keep
#include "lyra/runtime/object_change.hpp"           // IWYU pragma: keep
#include "lyra/runtime/object_ref.hpp"              // IWYU pragma: keep
#include "lyra/runtime/observable.hpp"              // IWYU pragma: keep
#include "lyra/runtime/plusargs.hpp"                // IWYU pragma: keep
#include "lyra/runtime/process_control.hpp"         // IWYU pragma: keep
#include "lyra/runtime/property_wait.hpp"           // IWYU pragma: keep
#include "lyra/runtime/random.hpp"                  // IWYU pragma: keep
#include "lyra/runtime/randomize.hpp"               // IWYU pragma: keep
#include "lyra/runtime/reaction.hpp"                // IWYU pragma: keep
#include "lyra/runtime/reflection.hpp"              // IWYU pragma: keep
#include "lyra/runtime/run_time_class.hpp"          // IWYU pragma: keep
#include "lyra/runtime/runtime.hpp"                 // IWYU pragma: keep
#include "lyra/runtime/runtime_effects.hpp"         // IWYU pragma: keep
#include "lyra/runtime/runtime_process.hpp"         // IWYU pragma: keep
#include "lyra/runtime/scope.hpp"                   // IWYU pragma: keep
#include "lyra/runtime/scope_exit.hpp"              // IWYU pragma: keep
#include "lyra/runtime/sequence.hpp"                // IWYU pragma: keep
#include "lyra/runtime/sim_time.hpp"                // IWYU pragma: keep
#include "lyra/runtime/simulation_entry.hpp"        // IWYU pragma: keep
#include "lyra/runtime/stacktrace.hpp"              // IWYU pragma: keep
#include "lyra/runtime/stated_storage.hpp"          // IWYU pragma: keep
#include "lyra/runtime/synchronization_object.hpp"  // IWYU pragma: keep
#include "lyra/runtime/trigger.hpp"                 // IWYU pragma: keep
#include "lyra/runtime/value_change_wait.hpp"       // IWYU pragma: keep
#include "lyra/runtime/value_families.hpp"          // IWYU pragma: keep
#include "lyra/runtime/var.hpp"                     // IWYU pragma: keep
#include "lyra/runtime/wait.hpp"                    // IWYU pragma: keep
#include "lyra/runtime/weak_reference.hpp"          // IWYU pragma: keep
#include "lyra/value/array_report.hpp"              // IWYU pragma: keep
#include "lyra/value/assert.hpp"                    // IWYU pragma: keep
#include "lyra/value/container_class.hpp"           // IWYU pragma: keep
#include "lyra/value/dpi_canonical.hpp"             // IWYU pragma: keep
#include "lyra/value/dpi_open_array.hpp"            // IWYU pragma: keep
#include "lyra/value/enumeration.hpp"               // IWYU pragma: keep
#include "lyra/value/format.hpp"                    // IWYU pragma: keep
#include "lyra/value/integral.hpp"                  // IWYU pragma: keep
#include "lyra/value/integral_format.hpp"           // IWYU pragma: keep
#include "lyra/value/ptr_read.hpp"                  // IWYU pragma: keep
#include "lyra/value/real.hpp"                      // IWYU pragma: keep
#include "lyra/value/scan.hpp"                      // IWYU pragma: keep
#include "lyra/value/string.hpp"                    // IWYU pragma: keep
#include "lyra/value/tagged_union.hpp"              // IWYU pragma: keep
#include "lyra/value/tuple.hpp"                     // IWYU pragma: keep
#include "lyra/value/unmanaged_ref.hpp"             // IWYU pragma: keep
#include "lyra/value/unpacked_array.hpp"            // IWYU pragma: keep
#include "lyra/value/wildcard_index.hpp"            // IWYU pragma: keep
