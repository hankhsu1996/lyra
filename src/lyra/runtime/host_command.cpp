#include "lyra/runtime/host_command.hpp"

#include <cstdlib>
#include <string>

#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/signal_watcher.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

namespace {

// The command runs as a child of this process and inherits its output, so
// whatever the design has written but not yet handed to the operating system
// would surface after the command's own output, and a file the design just
// wrote would reach the command incomplete.
void PublishPendingOutput(RuntimeEffects& runtime) {
  runtime.Files().FlushAll();
}

}  // namespace

// Once a stop has cut the design's output the command is not run, and answers
// as one the host could not start does, since what it would write lands past
// the time the run says it stopped at; nor is it run where a stop arrived while
// the design's output was handed over, which cuts it as that ends. A request
// to terminate arriving while the command runs is taken at once, the command
// left to end as it will; an interrupt is the command's, since C's `system`
// ignores it in its caller meanwhile.
auto RunHostCommand(RuntimeEffects& runtime, const value::String& command)
    -> value::Int {
  {
    const OutputOperation operation;
    if (operation.OutputCut()) return value::Int::FromInt(-1);
    PublishPendingOutput(runtime);
    if (OutputOperation::StopWaiting()) return value::Int::FromInt(-1);
  }
  const std::string terminal_command_line{command.View()};
  // The design asks for its command to be run as C's `system` runs one (LRM
  // 20.17.1), by the host's command processor.
  // NOLINTNEXTLINE(bugprone-command-processor)
  return value::Int::FromInt(std::system(terminal_command_line.c_str()));
}

auto RunNullHostCommand() -> value::Int {
  return value::Int::FromInt(std::system(nullptr));
}

}  // namespace lyra::runtime
