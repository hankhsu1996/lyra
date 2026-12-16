#pragma once

#include <compare>
#include <cstdint>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/pool_id.hpp"
#include "lyra/hir/delay3.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/strength_level.hpp"

namespace lyra::hir {

struct GateInstanceId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const GateInstanceId&) const
      -> std::strong_ordering = default;
};

// An output terminal of a gate (LRM 28.3): the net or variable it drives, and
// the parts of it the terminal names, which the gate writes each time it
// evaluates.
struct GateOutput {
  ExprId target;
  std::vector<StaticPrefix> writes;

  auto operator==(const GateOutput&) const -> bool = default;
};

// LRM 28.4: a gate of one output and any number of inputs, whose output is the
// logic its type names folded over every input.
enum class NInputGateType : std::uint8_t {
  kAnd,
  kNand,
  kOr,
  kNor,
  kXor,
  kXnor,
};

struct NInputGate {
  NInputGateType type;
  GateOutput output;
  std::vector<ExprId> inputs;

  auto operator==(const NInputGate&) const -> bool = default;
};

// LRM 28.5: a gate of one input and any number of outputs, each of which it
// drives with the input, inverted for `not`.
enum class NOutputGateType : std::uint8_t {
  kBuf,
  kNot,
};

struct NOutputGate {
  NOutputGateType type;
  std::vector<GateOutput> outputs;
  ExprId input;

  auto operator==(const NOutputGate&) const -> bool = default;
};

// LRM 28.6: a three-state driver, which drives its output with its data input,
// inverted for the `notif` gates, where its control input enables it -- at 1
// for the `if1` gates and at 0 for the `if0` ones -- and leaves it at high
// impedance where it does not.
enum class EnableGateType : std::uint8_t {
  kBufif0,
  kBufif1,
  kNotif0,
  kNotif1,
};

struct EnableGate {
  EnableGateType type;
  GateOutput output;
  ExprId data;
  ExprId control;

  auto operator==(const EnableGate&) const -> bool = default;
};

// LRM 28.10: a pull source, which places 1 for `pullup` and 0 for `pulldown`
// on every bit its terminal is connected to, at the strength the instance has,
// and reads nothing.
enum class PullGateType : std::uint8_t {
  kPullup,
  kPulldown,
};

struct PullGate {
  PullGateType type;
  GateOutput output;

  auto operator==(const PullGate&) const -> bool = default;
};

using GateKind = std::variant<NInputGate, NOutputGate, EnableGate, PullGate>;

// LRM 28.3: one instance of a built-in gate. Its terminals are expressions of
// the scope it stands in, as a continuous assignment's sides are. It drives
// its outputs at `strength` (LRM 28.3.2, 28.10), each change of them taking
// `delay` where it has one (LRM 28.16), and evaluates again whenever something
// in `sensitivity_list` changes, which is what its inputs read.
struct GateInstance {
  source::SpanId span;
  GateKind kind;
  support::DriveStrength strength;
  std::optional<Delay3> delay;
  std::vector<StaticPrefix> sensitivity_list;

  auto operator==(const GateInstance&) const -> bool = default;
};

}  // namespace lyra::hir
