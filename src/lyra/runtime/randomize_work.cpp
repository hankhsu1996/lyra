#include "lyra/runtime/randomize_work.hpp"

#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/run_options.hpp"

namespace lyra::runtime {

void RandomizeWork::Stop() const {
  throw SimulationError::LimitOfTheTool(
      "'randomize' needs more work to solve its constraints than '+{}{}' "
      "allows",
      SpellingOf(RunOption::kRandomizeNodes), NodeBudget());
}

}  // namespace lyra::runtime
