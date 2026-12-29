#pragma once

#include <cstdint>
#include <optional>
#include <set>
#include <utility>

namespace lyra::runtime {

class Scope;

// The connecting of a design's interface ports as the design resolves (LRM
// 25.3). A connection may name an interface through a port of any instance of
// the design (LRM 23.6), so no order over the scopes has every port connected
// before a name passes it: each name asks for the ones it passes, and the rest
// are connected as the walk reaches the scope holding their instances. One
// record serves the whole design, so a scope holds nothing for it.
class InterfacePortConnections {
 public:
  // An interface port of an instance, by its position among the members the
  // instance's class published.
  using Port = std::pair<const Scope*, std::int64_t>;

  // Has the port at `port` of `instance`, which `around` holds, connected.
  void Connect(Scope& around, const Scope& instance, std::int64_t port);

  // Has every port of the instances `around` holds connected.
  void ConnectAll(Scope& around);

  // Whether the body connecting the ports of the instances a scope holds is to
  // connect the one at `port` of `instance` now: it is the one asked for, or
  // all are, and nothing began connecting it before. That body asks this of
  // each connection it has, and makes those it is answered true for.
  [[nodiscard]] auto Claim(const Scope& instance, std::int64_t port) -> bool;

  // Every port of the design is connected, and what was kept is let go of.
  void DesignResolved();

 private:
  void Run(Scope& around, std::optional<Port> asked);

  std::set<Port> begun_;
  // The one asked for now, nothing where every one of a scope is.
  std::optional<Port> asked_;
  bool all_connected_ = false;
};

}  // namespace lyra::runtime
