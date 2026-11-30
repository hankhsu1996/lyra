#pragma once

// Lowering of loop statements (LRM 12.7): `for`, `while`, `do ... while`,
// `repeat`, and `forever`, and the loops other lowerings are built from: ones
// that count, and one over an associative array's keys.

#include <cstdint>
#include <functional>
#include <optional>
#include <string>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// A loop that counts out the positions below `count` and runs `body_scope` at
// each, with the count read once before the first iteration. `position` is the
// caller's local, so a body that names which iteration it is reads that local
// and one that does not simply leaves it alone. It takes an already lowered
// count and an already built body, so a caller whose body is not a source
// statement reaches the same loop as one whose body is. The declarations it
// needs are appended to `block`, whose statements must therefore run before the
// returned loop. `break_label` is the label a `break` that names this loop
// carries, absent where none does.
auto BuildCountingLoopStmt(
    const mir::CompilationUnit& unit, WalkFrame frame, mir::Builder block,
    mir::ExprId count, mir::LocalId position, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label = std::nullopt) -> mir::Stmt;

// The same loop over a position that stands in storage of its own, which
// outlives the loop where something still reads it afterwards: `position` is
// the path to that storage, named in `block`, and evaluates nothing.
auto BuildCountingLoopStmt(
    const mir::CompilationUnit& unit, WalkFrame frame, mir::Builder block,
    mir::ExprId count, const AccessPath& position, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt;

// Which end of a container a loop over its entries starts from.
enum class WalkOrder : std::uint8_t { kFromFirst, kFromLast };

// The loop over the positions below `count`, from 0 up or from the last down
// to 0 as `order` says -- a search for the last entry that satisfies something
// walks from the last, so it stops at the first one it meets. `break_label` is
// as a counting loop's is.
auto BuildPositionWalkStmt(
    const mir::CompilationUnit& unit, WalkFrame frame, mir::Builder block,
    mir::ExprId count, mir::LocalId position, WalkOrder order,
    mir::BlockId body_scope, std::optional<mir::LabelId> break_label)
    -> mir::Stmt;

// The loop over an associative array's keys (LRM 7.9.4 -- 7.9.7): a `for`
// whose counter holds what `first` and then `next` answer -- `last` and then
// `prev` for a loop from the last key -- each leaving the key it visited where
// `key` names. An array holding no entry answers 0 to the first of the pair,
// so the body never runs, and a `continue` lands on the step, which is what
// advances the key (LRM 12.8). Each traversal is a sequence of steps of its
// own, and `array` and `key` are asked for in the frame of each, since a node
// belongs to the block it is added to. `break_label` is as a counting loop's
// is.
auto BuildKeyLoopStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const std::function<mir::ExprId(const WalkFrame&)>& array,
    const std::function<AccessPath(const WalkFrame&)>& key,
    mir::TypeId key_type, WalkOrder order, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label) -> mir::Stmt;

// A loop over a declared range (LRM 7.4): the variable `index` reaches takes
// each index in turn, from `left` through `right` in the direction the range
// runs, and `body_scope` runs at each. `index` is a path as the stored position
// of a counting loop is, and `break_label` is as that loop's is.
auto BuildRangeLoopStmt(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& index, std::int64_t left, std::int64_t right,
    mir::BlockId body_scope, std::optional<mir::LabelId> break_label)
    -> mir::Stmt;

// How many times a repeat runs its body for the count the source writes (LRM
// 12.7.2, and the repeat event control of LRM 9.4.5), as a machine integer:
// none where the value holds an unknown or high-impedance bit or is negative,
// and otherwise the number it is -- a real's the integer it rounds to (LRM
// 6.12.1) -- or the most a machine integer holds where it is more. The count
// is evaluated once, into a local of `frame`'s block.
[[nodiscard]] auto BuildRepeatTripCount(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId count)
    -> mir::ExprId;

// A loop running `body_scope` `trip_count` times, a machine integer read once
// before the first pass, for a body that never asks which pass this is.
// `break_label` is as a counting loop's is.
auto BuildRepeatLoopStmt(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId trip_count, mir::BlockId body_scope,
    std::optional<mir::LabelId> break_label = std::nullopt) -> mir::Stmt;

auto LowerForStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ForStmt& f) -> diag::Result<mir::Stmt>;

auto LowerWhileStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::WhileStmt& w) -> diag::Result<mir::Stmt>;

auto LowerDoWhileStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::DoWhileStmt& d) -> diag::Result<mir::Stmt>;

auto LowerRepeatStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::RepeatStmt& r) -> diag::Result<mir::Stmt>;

auto LowerForeverStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ForeverStmt& f) -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir
