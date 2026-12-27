#pragma once

#include <variant>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class ConnectableNet;
class Observable;

// Every wait enrolled on a place, as a write of the whole place reaches them,
// where they may stand in more than one list.
struct WholePlace {
  Observable* place;

  auto operator==(const WholePlace&) const -> bool = default;
};

// Every wait enrolled under one name of a net, as a change of every position
// of that name reaches them under it alone.
struct WholeNameAlone {
  ConnectableNet* net;

  auto operator==(const WholeNameAlone&) const -> bool = default;
};

// Every wait a write of every position of a net reaches, under every name of
// the physical nets those positions are.
struct WholeNet {
  ConnectableNet* net;

  auto operator==(const WholeNet&) const -> bool = default;
};

// What a walk of the waits a write reaches hands over: a list of waits, or a
// whole that stands for every list inside it, handed as one and unwalked, so
// whoever walks many writes can expand each whole once however many reach it.
using WaitsReached = std::variant<
    IntrusiveHList<WaitMembership>*, WholePlace, WholeNameAlone, WholeNet>;

}  // namespace lyra::runtime
