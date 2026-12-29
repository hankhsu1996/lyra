#include "lyra/base/simulation_error.hpp"

#include <format>
#include <stdexcept>
#include <string_view>
#include <utility>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/source_location.hpp"

namespace lyra {

namespace base {

auto BoundSourceLocation(std::string_view what) -> SourceLocation {
  const SourceLocation at = CurrentSourceLocation();
  if (!at.IsValid()) {
    throw InternalError(
        std::format(
            "a failure of the design is raised under no operation of the "
            "design, so nothing bound where it was written: {}",
            what));
  }
  return at;
}

}  // namespace base

SimulationError::SimulationError(base::DiagMessage message)
    : SimulationError(Cause::kTheDesign, std::move(message)) {
}

SimulationError::SimulationError(Cause cause, base::DiagMessage message)
    : std::runtime_error(std::move(message).TakeText()),
      at_(base::BoundSourceLocation(what())),
      cause_(cause) {
}

SimulationError::SimulationError(
    base::NoSourceLocation no_location, base::DiagMessage message)
    : std::runtime_error(std::move(message).TakeText()),
      at_(static_cast<base::SourceLocation>(no_location)),
      cause_(Cause::kTheDesign) {
}

SimulationError::~SimulationError() = default;

}  // namespace lyra
