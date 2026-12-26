#include "lyra/runtime/randomize_work.hpp"

#include "lyra/base/simulation_error.hpp"
#include "lyra/runtime/randomization.hpp"

namespace lyra::runtime {

void RandomizeWork::Stop() const {
  throw SimulationError::LimitOfTheTool(
      "'randomize' needs more work to solve its constraints than '+{}{}' "
      "allows",
      RandomizeSettings::kNodeBudgetOption, NodeBudget());
}

}  // namespace lyra::runtime
