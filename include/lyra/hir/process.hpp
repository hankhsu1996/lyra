#pragma once

#include <compare>
#include <cstdint>
#include <variant>

#include "lyra/base/pool_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::hir {

struct ProcessId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const ProcessId&) const -> std::strong_ordering = default;
};

// The procedure kinds of LRM 9.2. A general `always` and an `always_ff` carry
// whatever timing they have inside the body -- `always @*` its implicit list
// inside the body's timing control -- while an `always_comb` and an
// `always_latch` wait, after the body, on a list the procedure states
// (LRM 9.2.2.2.1, 9.2.2.3): what it reads, what it writes, and the function
// calls it makes, which report what their functions read and write. An
// `initial`, a general `always` and an `always_ff` state what they write as
// their body runs, and the calls whose functions state theirs, for the run to
// order what those writes wake after them; they state no read. A `final` runs
// once nothing else will (LRM 9.2.3), so what it writes wakes nothing to order.
struct InitialProcess {
  AccessSummary summary;

  auto operator==(const InitialProcess&) const -> bool = default;
};
struct FinalProcess {
  auto operator==(const FinalProcess&) const -> bool = default;
};
struct AlwaysProcess {
  AccessSummary summary;

  auto operator==(const AlwaysProcess&) const -> bool = default;
};
struct AlwaysFfProcess {
  AccessSummary summary;

  auto operator==(const AlwaysFfProcess&) const -> bool = default;
};
struct AlwaysCombProcess {
  AccessSummary summary;

  auto operator==(const AlwaysCombProcess&) const -> bool = default;
};
struct AlwaysLatchProcess {
  AccessSummary summary;

  auto operator==(const AlwaysLatchProcess&) const -> bool = default;
};

using ProcessKind = std::variant<
    InitialProcess, FinalProcess, AlwaysProcess, AlwaysFfProcess,
    AlwaysCombProcess, AlwaysLatchProcess>;

struct Process {
  ProcessKind kind;
  source::SpanId span;
  ProceduralBody body;
  StmtId root_stmt{};

  auto operator==(const Process&) const -> bool = default;
};

}  // namespace lyra::hir
