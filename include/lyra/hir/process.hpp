#pragma once

#include <optional>
#include <variant>

#include "lyra/base/id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::hir {

using ProcessId = base::Id<struct ProcessIdTag>;

// The procedure kinds of LRM 9.2. A general `always` and an `always_ff` carry
// whatever timing they have inside the body -- `always @*` its implicit list
// inside the body's timing control -- while an `always_comb` and an
// `always_latch` wait, after the body, on a list the procedure states
// (LRM 9.2.2.2.1, 9.2.2.3): what it reads, what it writes, and the function
// calls it makes, which report what their functions read and write. An
// `initial`, a general `always` and an `always_ff` state the same of their
// text, which none of their waits needs: the run orders them by it, and may
// leave one idle at an edge. A `final` runs once nothing else will (LRM 9.2.3),
// so what it accesses matters to no other process.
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
  // The deferred immediate assertion the procedure stands for, which the
  // source writes outside procedural code and LRM 16.4.3 treats as though an
  // `always_comb` held it. None where the source writes the procedure, and
  // where the build leaves the assertion out.
  std::optional<ControlledAssertionId> assertion;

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
