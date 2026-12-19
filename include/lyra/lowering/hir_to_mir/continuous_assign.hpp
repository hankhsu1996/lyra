#pragma once

#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <variant>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/delay3.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/process_code.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/strength_level.hpp"

namespace lyra::lowering::hir_to_mir {

// A drive the run carries: a statement at Resolve attached it, and it runs no
// process of its own.
struct CarriedDrive {};

// What a continuous drive lowers to: the code of the process it runs, or a
// drive the run carries.
using LoweredDrive = std::variant<ProcessCode, CarriedDrive>;

// A continuous assignment of the scope, lowered as the drive it states (LRM
// 10.3), evaluated by code run as `evaluated_in` says: the scope's own, or, for
// an output port's connection, the child's (LRM 24.3.2).
auto LowerContinuousAssign(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const hir::ContinuousAssign& src, support::ScopeExecution evaluated_in)
    -> diag::Result<LoweredDrive>;

// What a drive's transitions are transitions of.
enum class TransitionOf : std::uint8_t {
  // An output driven at its strengths: a gate's, and a scalar net's, which a
  // continuous assignment drives as a gate does (LRM 10.3.3, 10.3.4, 28.3.2).
  // A value it gives at high impedance is a z, and the value it changes to
  // picks its delay (LRM 28.16).
  kOutput,
  // The value it is given, as given: a vector net's right-hand side, which
  // picks its delay (LRM 10.3.3), a variable's, which keeps no strength (LRM
  // 10.3.4), and any other value given at strengths that drive both 0 and 1.
  kGivenValue,
};

// A value built in the body that gives it.
using BuiltDriveValue =
    std::function<diag::Result<mir::ExprId>(const WalkFrame&)>;

// What a drive gives that no expression of the scope wrote: a value of a type
// of its own, which reaches the target converted as an assignment converts it
// (LRM 23.3.3), and for a three-state driver whether it drives it, which it
// does where `enable` is 1, does not where it is 0, and may where it is x (LRM
// 28.6).
struct BuiltDrive {
  BuiltDriveValue value;
  std::optional<BuiltDriveValue> enable;
};

// What a drive gives each time it runs: an expression the scope wrote, or a
// value built where it is given.
using DriveSource = std::variant<const hir::Expr*, BuiltDrive>;

// A continuous drive as its caller states it: where it writes, what it gives,
// the strengths it gives a 0 and a 1 at (LRM 28.11), what its transitions are
// of, the delays they take (LRM 10.3.3, 28.16), what it waits on, the parts it
// writes, and how the code evaluating it is run -- in the reactive region set
// where that is a program instance's (LRM 24.3.2).
struct ContinuousDrive {
  DriveDestination destination;
  DriveSource source;
  support::DriveStrength strength;
  TransitionOf transition;
  std::optional<hir::Delay3> delay;
  std::span<const hir::StaticPrefix> sensitivity;
  DriveWrites writes;
  support::ScopeExecution evaluated_in;
};

// Lowers `drive` (LRM 10.3.2), answering the code of the process it runs or
// that the run carries it. A drive giving the whole of a net, or of a variable
// read through the member standing for it, the whole of an object of its type,
// as that object holds it, is one statement at Resolve attaching a driver the
// run carries, and has no process. Any other is a driver attached at Resolve
// for each place of its target that is part of a net, which the net resolves
// with its other drivers (LRM 6.5); each variable it writes told at Initialize
// that it is driven; and a coroutine on the scope's object that writes every
// place its share each time what it reads changes. A drive carrying a delay
// schedules each new value instead, replacing the one pending, and a timer's
// firing writes it. A drive with no delay states the places it writes as a
// hint, since it writes them as it runs; a delayed one writes them from a
// timer, which no pass orders. The three frames address the same object, each
// in its phase's body.
auto LowerContinuousDrive(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    const WalkFrame& resolve_frame, const WalkFrame& init_frame,
    const ContinuousDrive& drive) -> diag::Result<LoweredDrive>;

}  // namespace lyra::lowering::hir_to_mir
