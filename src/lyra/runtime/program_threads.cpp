#include "lyra/runtime/program_threads.hpp"

#include <memory>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"

namespace lyra::runtime {

ProgramThreads::ProgramThreads() {
  roots_ending_.observer = Observer(this);
  roots_.AllEndedCondition().PushBack(roots_ending_);
}

void ProgramThreads::AdoptRoot(std::shared_ptr<RuntimeProcess> root) {
  roots_.Adopt(std::move(root));
}

void ProgramThreads::RootsEnded(RuntimeEffects& effects) {
  // Where the program is ending its threads already, that call ends the rest.
  if (!ended_) {
    EndEveryThread(effects);
  }
  AsRuntime(effects).ProgramEnded();
}

void ProgramThreads::Exit(RuntimeEffects& effects) {
  EndEveryThread(effects);
  if (const RuntimeProcess* const caller = effects.RunningProcessIfMade();
      caller == nullptr || !caller->TerminationIsDue()) {
    throw InternalError(
        "ProgramThreads::Exit: the thread calling $exit is not among its "
        "program's -- please report this as a bug");
  }
  RaiseUnclaimableEffect();
}

void ProgramThreads::EndEveryThread(RuntimeEffects& effects) {
  ended_ = true;
  roots_.EndAll(effects);
}

}  // namespace lyra::runtime
