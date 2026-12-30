#pragma once

#include <variant>

#include "lyra/mir/block_body_ordinal.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::mir {

// The object every instance of the body's unit is.
struct RootObject {
  auto operator==(const RootObject&) const -> bool = default;
};

// The object a run-time class of the class at `class_path` of the body's unit
// holds its static properties in (LRM 8.9, 8.25), where the program states that
// run-time class.
struct StaticsObject {
  support::DefPath class_path;

  auto operator==(const StaticsObject&) const -> bool = default;
};

// Which object of the unit body compiling it an entry makes: what whoever
// assembles the program names the entry by, beside the unit and the body.
using ObjectOfBody = std::variant<RootObject, BlockBodyOrdinal, StaticsObject>;

}  // namespace lyra::mir
