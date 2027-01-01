#pragma once

#include <cstdint>
#include <functional>
#include <optional>
#include <string_view>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/access_summary.hpp"

namespace lyra::lowering::hir_to_mir {

class StructuralScopeLowerer;
class UnitLowerer;

[[nodiscard]] auto LandsAsTheBodyRuns(const hir::WrittenPart& written) -> bool;

// The writes of `summary` that land as the body runs, and the calls whose
// functions state theirs. An update a nonblocking assignment schedules lands in
// a region of its own (LRM 4.4.2.4), where nothing the body does is ordered.
[[nodiscard]] auto WritesAsTheBodyRuns(const hir::AccessSummary& summary)
    -> hir::AccessSummary;

// Where what `reached` names lies, as the record the library reads a location
// from: from the object the local `on` holds, or from an address the program
// holds before it runs, and the steps from there -- a field stepped into, a
// pointer followed, a step into what the library keeps for a run-time class.
// `reached`, made in `body`, is a place or a pointer to one made of those steps
// alone, as a debugger's location expression is (DWARF's `DW_OP_*`); a cast
// between pointers is no step. A body run on nothing has no `on`, and reaches
// only what lies at an address.
[[nodiscard]] auto LocationOf(
    const mir::CompilationUnit& unit, const mir::Block& body,
    mir::ExprId reached, std::optional<mir::LocalId> on) -> mir::ConstantValue;

// The static prefix naming the whole of a variable or a net a scope declares,
// whose storage, of type `storage`, lies at `location`, as a constant of the
// unit, by which the library reaches what a write to it is reported to.
[[nodiscard]] auto InternWholeStoragePrefix(
    UnitLowerer& unit_lowerer, const mir::StorageLocation& location,
    mir::TypeId storage) -> mir::ConstantId;

// What a trampoline accesses (DWARF's `DW_AT_trampoline`): nothing of its own,
// and the body it enters, the method at `position` among those the scope class
// of the instance `receiver` locates introduces.
[[nodiscard]] auto TrampolineSummary(
    const mir::CompilationUnit& unit, mir::ConstantValue receiver,
    std::uint32_t position) -> mir::ConstantValue;

// A summary of what a body accesses, member by member, each that a body states
// nothing of holding nothing.
struct AccessSummaryParts {
  std::vector<mir::ConstantValue> reads;
  std::vector<mir::ConstantValue> compared_reads;
  std::vector<mir::ConstantValue> declared_statics;
  std::vector<mir::ConstantValue> writes;
  std::vector<mir::ConstantValue> calls;
  mir::ConstantValue observe = mir::NullConstant();
  mir::ConstantValue unreportable = mir::NullConstant();
  mir::ConstantValue trampoline = mir::NullConstant();
  bool only_accesses_storage = false;
};

// What a body accesses, read without running it (LRM 9.2.2.2.1), built as the
// record the library reads (`abi::AccessSummary`). Each part is handed over as
// the storage it starts at, lowered in `Frame()`, and the positions of the part
// of it named. `Frame()` is the frame of the body's own observation of the
// parts whose value only a comparison tells changed, which starts by restoring
// what the body runs on from the erased address it is handed. Where the storage
// lies and each position, a number or the member of the object the body runs
// on holding it, the record states outright, and it names the observation only
// where the body compares a part. A record is the same however often it is
// read, so it is stated once for the body and shared by everything running
// it.
class AccessSummaryBuilder {
 public:
  // Binds, in `frame`, what the body runs on from `on`, the erased address
  // the observation is handed, as entering the body binds it from what a call
  // hands it; nothing for a body run on nothing.
  using Restore = std::function<BoundImplicitParameters(
      const WalkFrame& frame, mir::ExprId on)>;

  // The observation of a part's value, which a watch of it compares at each
  // candidacy (LRM 9.4.2), declared in the frame it is handed.
  using Observe =
      std::function<diag::Result<mir::LocalId>(const WalkFrame& frame)>;

  // A record of the body `root` lowers, whose observation is restored by
  // `restore`, inside `scope`, whose object holds what elaboration settled
  // for it, none for a body inside no scope of the design hierarchy.
  AccessSummaryBuilder(
      UnitLowerer& unit_lowerer, const StructuralScopeLowerer* scope,
      const WalkFrame& root, const Restore& restore);
  AccessSummaryBuilder(const AccessSummaryBuilder&) = delete;
  auto operator=(const AccessSummaryBuilder&) -> AccessSummaryBuilder& = delete;
  AccessSummaryBuilder(AccessSummaryBuilder&&) = delete;
  auto operator=(AccessSummaryBuilder&&) -> AccessSummaryBuilder& = delete;
  ~AccessSummaryBuilder() = default;

  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return restored_.frame;
  }

  // A part the body's text reads, in `storage`.
  void AddRead(mir::ExprId storage, const hir::PartPositions& part);

  // The same for a part only a comparison of its value tells changed, which a
  // list of what wakes a procedure watches by `observe` (LRM 9.4.2).
  auto AddCompared(
      mir::ExprId storage, const hir::PartPositions& part,
      const Observe& observe) -> diag::Result<void>;

  // A static variable the body declares, which a list leaves out (LRM
  // 9.2.2.2.1 a).
  void AddDeclaredStatic(mir::ExprId storage, const hir::PartPositions& part);

  // A part the body writes, landing as `lands` says, and reaching all of the
  // part or somewhere inside it.
  void AddWritten(
      mir::ExprId storage, const hir::PartPositions& part,
      support::WriteLands lands, support::WriteReach reach);

  // A body a call enters, which the record follows without running it: a
  // function named outright, or one the class of the object it is made on
  // gives (LRM 23.8, 25.7, 8.26). `in_action` is whether the call stands in an
  // immediate assertion's action block, whose reads no implicit list has (LRM
  // 9.2.2.2.1).
  void AddCall(const ResolvedCallee& entered, bool in_action);

  // Running the body does nothing beside what the record states and what the
  // bodies its calls enter do.
  void SetOnlyAccessesStorage();

  // What the body reads cannot be stated, for `why`, at `at`: a report asking
  // what it reads is refused (LRM 9.4.2), and nothing else is stated.
  void Refuse(std::string_view why, source::SpanId at);

  // The record, every part given.
  [[nodiscard]] auto Build() && -> mir::ConstantValue;

 private:
  // The restored binding of what the body runs on, built in the
  // observation's body.
  auto Restored(const WalkFrame& root, const Restore& restore)
      -> BoundImplicitParameters;

  // A static prefix of `part` of `storage`.
  auto PrefixOf(mir::ExprId storage, const hir::PartPositions& part)
      -> mir::ConstantValue;

  // `position` as the record states it.
  auto PositionOf(const hir::SettledPosition& position) -> mir::ConstantValue;

  UnitLowerer* unit_lowerer_;
  const StructuralScopeLowerer* scope_;
  mir::CallableCode observe_;
  CallableBindings bindings_;
  mir::LocalId on_;
  mir::LocalId observations_;
  BoundImplicitParameters restored_;
  AccessSummaryParts parts_;
  std::optional<mir::ConstantValue> unreportable_;
};

// The record of a body the tool writes whose one access is a call of
// `callee`, made in `code`'s body on what it runs on: a body standing for a
// subroutine another body defines (LRM 25.7), which a call of it reaches. One
// standing for a task has none: a task's body is a coroutine, which neither an
// evaluation nor an implicit list follows a call into (LRM 9.4.2, 9.2.2.2.1),
// so nothing asks what it accesses.
[[nodiscard]] auto CallingSummary(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    const mir::Callee& callee) -> std::optional<mir::ConstantValue>;

// `record`, what a body no call names accesses -- a process, a construction --
// as a constant of the unit, which every record of the same content shares.
[[nodiscard]] auto InternSummary(
    const mir::CompilationUnit& unit, mir::ConstantValue record)
    -> mir::ConstantId;

}  // namespace lyra::lowering::hir_to_mir
