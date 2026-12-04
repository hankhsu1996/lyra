#include "lyra/runtime/finished_output.hpp"

#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/signal_watcher.hpp"
#include "lyra/runtime/value_dumps.hpp"

namespace lyra::runtime {

// The dumps' writers are asked first and waited on last, as a stop's ending
// does: they finish while the files are handed over, which a destination
// nobody reads can hold without end, and a dump given up is named after what
// the design wrote before it.
void DeliverFinishedOutput() noexcept {
  if (!CrashTakesTheEnding()) {
    return;
  }
  BeginFinishingDumps();
  DeliverFinishedFiles();
  AwaitFinishedDumps();
}

}  // namespace lyra::runtime
