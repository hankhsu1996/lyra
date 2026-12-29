#include "lyra/runtime/interface_port_connections.hpp"

#include <cstdint>
#include <optional>
#include <utility>

#include "lyra/runtime/scope.hpp"

namespace lyra::runtime {

void InterfacePortConnections::Connect(
    Scope& around, const Scope& instance, std::int64_t port) {
  const Port asked{&instance, port};
  if (all_connected_ || begun_.contains(asked)) return;
  Run(around, asked);
}

void InterfacePortConnections::ConnectAll(Scope& around) {
  Run(around, std::nullopt);
}

void InterfacePortConnections::Run(Scope& around, std::optional<Port> asked) {
  // A connection may ask for another while it is made.
  const std::optional<Port> before = std::exchange(asked_, asked);
  around.ConnectChildPorts();
  asked_ = before;
}

auto InterfacePortConnections::Claim(const Scope& instance, std::int64_t port)
    -> bool {
  const Port claimed{&instance, port};
  if (asked_.has_value() && *asked_ != claimed) return false;
  return begun_.insert(claimed).second;
}

void InterfacePortConnections::DesignResolved() {
  all_connected_ = true;
  begun_.clear();
}

}  // namespace lyra::runtime
