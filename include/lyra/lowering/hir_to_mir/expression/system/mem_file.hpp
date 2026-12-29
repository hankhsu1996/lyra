#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

// The memory a task names to load or dump by its indices.
[[nodiscard]] auto NameMemory(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::Expr& memory)
    -> diag::Result<NamedMemory>;

// The memory a load writes, as the target of that write.
[[nodiscard]] auto MemoryWriteTarget(
    const UnitLowerer& unit_lowerer, AccessPath path, const hir::Expr& memory)
    -> Lvalue;

// A memory as the entry moving its words is told of it (LRM 21.3.4.4, 21.4,
// 21.5): its words' type, how many dimensions reach one, and the declared range
// of each, highest first, as the entry's operand, which holds none for a memory
// whose own code answers its addresses. A slice's highest dimension is the
// indices it holds. An associative array also states how many bits its
// index type has (LRM 21.4.1).
struct MemoryDescription {
  hir::TypeId element;
  std::size_t dimensions = 0;
  mir::ExprId ranges;
  std::optional<std::uint64_t> index_width;
};

// The memory of type `type` that `task` names at `span`, sliced to `slice`
// where the source selects a run of it.
[[nodiscard]] auto DescribeMemory(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type,
    const std::optional<SliceIndices>& slice, std::string_view task,
    source::SpanId span) -> diag::Result<MemoryDescription>;

// The addresses of `memory` a call names, as the one operand the entry moving
// its words takes them in. Each is an index into the memory (LRM 21.4), so one
// holding x or z stays unknown, and one past every index a declared or 0-based
// range can have stays outside it (LRM 7.4.5). A real is first converted as to
// a `longint`, which rounds it (LRM 6.12.1). An associative array takes the
// bits its index type has (LRM 7.8.4).
[[nodiscard]] auto BuildMemoryAddresses(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const MemoryDescription& memory, std::span<const hir::ExprId> named)
    -> diag::Result<mir::ExprId>;

// LRM 21.4 / 21.5 memory file transfer. A void task appearing only in statement
// position, over an unpacked-array memory whose element lowers to a packed
// vector. `direction` selects the two shapes: a load (`$readmem{h,b}`) writes
// the memory, so it is an output argument and round-trips through a copy-out
// temp (LRM 13.5) -- copy-in initialized from the memory's current value so
// words the file does not address survive, filled by the runtime, then written
// back; a dump (`$writemem{h,b}`) reads the memory, so it lowers as a plain
// input read with no writeback. The memory's ranges, the addresses the call
// names and the digit radix ride as ordinary operands.
auto LowerMemFileSystemSubroutineCallStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call,
    const support::MemFileSystemSubroutineInfo& info)
    -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir
