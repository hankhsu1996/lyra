#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <span>
#include <string_view>
#include <unordered_set>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/trigger.hpp"

namespace lyra::runtime {

class Observable;
class RuntimeEffects;

// The places one evaluation of a waited expression reached (LRM 9.4.2), which
// the process then waits on: reaching any of them is a candidacy, and the
// process decides by evaluating again. Every function and construction the
// evaluation runs is handed it, states the cells its text reads as it is
// entered and what it reaches through a handle as it reaches it, and hands it
// on to what it calls; so the places are what this evaluation read, wherever
// the code reading them was compiled.
//
// Every member is defined in the library: a unit stating a wait builds and
// destroys these, and a definition written here would be compiled again by
// each such unit.
//
// The implicit list of an `always_comb` or `always_latch` is collected into one
// too, once, before the procedure first runs (LRM 9.2.2.2.1), and is told what
// it excludes as well as what is read. Nothing runs to collect it: each
// function called states what its text reads, what it writes and the static
// variables it declares, and has the functions it calls do the same, each once
// on each thing it runs on; the list excludes the last two.
//
// A constant function call hands one too (LRM 13.4.3), into which nothing is
// stated: it tells each function it reaches that the call is a constant
// function call, so the function runs the form such a call runs.
//
// The hints the compiler states of a static process are said into one as well,
// the way an implicit list is collected, as the run takes them where the
// process is registered: what the process writes as it runs, which orders the
// reactions those writes reach after it (`ReactionOrder`). Only a write that
// lands as the process runs is stated, never a nonblocking one, whose update
// lands in a region of its own (LRM 4.4.2.4).
class AccessReport {
 public:
  // A part of a place, as a body names one it declares or excludes.
  struct PartOfPlace {
    Observable* place = nullptr;
    VariablePart part;
  };

  // A part of the storage a body writes, as the body names it.
  struct PartOfStorage {
    WrittenStorage storage;
    VariablePart part;
  };

  // The one a waited evaluation (LRM 9.4.2) hands each function it calls,
  // nothing stated into it yet.
  [[nodiscard]] static auto ForWaitedEvaluation() -> AccessReport;
  // The same for a procedure's implicit list (LRM 9.2.2.2.1), which no
  // evaluation makes: a function called to report into it states what it reads
  // and never runs, so collecting the list does nothing the procedure would
  // not.
  [[nodiscard]] static auto ForImplicitList() -> AccessReport;
  // The one a constant function call hands each function it calls (LRM
  // 13.4.3), into which nothing is stated: a function handed it runs the body
  // such a call runs, acting on nothing but its value.
  [[nodiscard]] static auto ForConstantEvaluation() -> AccessReport;
  // The one the run has a process's hints said into, which no evaluation makes
  // either: a function called to report into it states what it accesses and
  // never runs, and only what is written is read back.
  [[nodiscard]] static auto ForWrites() -> AccessReport;

  AccessReport(const AccessReport&) = delete;
  auto operator=(const AccessReport&) -> AccessReport& = delete;
  AccessReport(AccessReport&&) noexcept;
  auto operator=(AccessReport&&) noexcept -> AccessReport&;
  ~AccessReport();

  // A place the expression reads: which part of it, by the steps that reach
  // the part, and which positions of that part, as a trigger reads them. A
  // member of the instance a virtual interface holds is stated whole.
  void Add(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count);

  // The same for a part of a place an implicit list reads whose value no write
  // can say has changed -- one inside a value whose type states no parts, or
  // one reached through a reference -- with `part`, the observation of that
  // part's value, which its leaf compares at each candidacy (LRM 9.4.2).
  void AddCompared(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count, Observation part);

  // An object a property is read on, which one event source covers whole (LRM
  // 9.4.2). One nothing owns yet is being constructed by this evaluation,
  // which a later one constructs afresh, so it is not watched.
  void AddObject(GcObject* object);

  // An object a weak reference answered (LRM 8.30.3), whose expiry changes
  // what the reference answers: `expiry` is where the object tells it, and
  // `referent` holds the object until the wait has enrolled there.
  void AddExpiry(
      IntrusiveList<WaitMembership>& expiry, std::shared_ptr<void> referent);

  // A place an implicit list excludes (LRM 9.2.2.2.1) that no write of the
  // pass lands on as it runs: a static variable a body declares, whole, or
  // the target of a nonblocking assignment. Which part of it and which bits of
  // that part, as a read names them. Only a body collecting into an implicit
  // list, or into what a pass writes, states these.
  void Exclude(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count);

  // A part a body writes as it runs, all of it, which an implicit list
  // excludes and the run orders the readers of after the process.
  void AddWritten(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count);

  // A part a body writes somewhere inside as it runs -- at an index a select
  // names that no part path names, an entry of an associative array -- which
  // excludes nothing, since it may leave most of the part alone, and orders
  // every reader of the part.
  void AddWrittenSomewhereInside(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count);

  // Every part stated written, all of it or somewhere inside.
  [[nodiscard]] auto Written() const -> std::span<const PartOfStorage> {
    return written_;
  }

  // Makes what was reported a procedure's implicit list (LRM 9.2.2.2.1), once
  // everything is reported: what is excluded is taken out of what was read,
  // and each part of a place is listed once. Excluding the whole of a part
  // takes every read of that part and of anything in it; excluding some bits
  // of a part takes those bits out of a read naming bits of it, and leaves a
  // read of the whole part alone, since what is left of a whole is not known
  // here -- a wake more, never one fewer. Excluding part of what was read
  // leaves that read alone the same way. A part whose value its leaf compares
  // is listed as it was read, unless what is excluded takes all of it.
  void SettleAsImplicitList();

  // Whether a function collecting into this report goes on to state what it
  // accesses and has its callees do the same, one or zero, the carrier a
  // machine answer crosses as: one the first time the function named `form`,
  // a name no other function of the program has, is reached on `on` -- what it
  // runs on, or null where it runs on nothing -- and zero after. What it states
  // is fixed by its text and what it runs on, so a function reached again, by a
  // cycle of calls or by another path, adds nothing, and collecting costs what
  // the functions reached state rather than how many paths reach them.
  auto Visit(const char* form, const void* on) -> std::int64_t;

  // Whether a function handed this report runs its body, one or zero: one
  // handed it by a waited evaluation or a constant function call does, the
  // evaluation needing its value, and one collecting into an implicit list
  // does not, since nothing the procedure would not do may happen to collect
  // it.
  [[nodiscard]] auto RunsTheBody() const -> std::int64_t;

  // Whether what a function handed this report reads is asked of it, one or
  // zero: a waited evaluation and an implicit list ask it, and what a process
  // writes does not, so a function reading what no wait can watch yet refuses
  // only a report that asks.
  [[nodiscard]] auto StatesReads() const -> std::int64_t;

  // Whether a function handed this report runs the body a constant function
  // call runs (LRM 13.4.3), one or zero.
  [[nodiscard]] auto EvaluatesAsConstant() const -> std::int64_t;

  // The extent of the evaluation this report is made for. Foreign code reads
  // SystemVerilog data only through the exported functions it calls (LRM
  // 35.5.3), and a report cannot be handed across the foreign boundary, so
  // while the evaluation runs, an exported function called from foreign code
  // reports here, as the function the evaluation called does. Ending it hands
  // that back to whatever was in progress when it began.
  void BeginEvaluation(RuntimeEffects& effects);
  void EndEvaluation(RuntimeEffects& effects) noexcept;

  // Lists each place and each expiry a waited evaluation stated once, so the
  // wait parking on what it reached enrols on each once.
  void SettleAsReached();

  // What a waited evaluation reached, once settled: the places it watches, and
  // the objects whose expiry it watches.
  [[nodiscard]] auto Reached() const -> std::span<const Trigger> {
    return reached_;
  }
  [[nodiscard]] auto Expiries() const
      -> std::span<IntrusiveList<WaitMembership>* const> {
    return expiries_;
  }

  // Leaves the report empty for whatever is stated into it next, keeping its
  // storage. The objects what was reached lies in are held only until the wait
  // has enrolled on it, since a wait watching an object does not refer to it
  // (LRM 8.29), so this lets them go.
  void Clear() noexcept;

  // The implicit list, once settled.
  [[nodiscard]] auto ImplicitList() const -> std::span<const Trigger> {
    return reached_;
  }

 private:
  // The part `steps` reach from `place`, and which positions of it.
  static auto PartAt(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count) -> VariablePart;

  // What the evaluation handing this report on to each function it calls is.
  enum class Purpose : std::uint8_t {
    // A waited evaluation (LRM 9.4.2), which needs the value of the function
    // it calls and so runs it.
    kWaitedEvaluation,
    // A procedure's implicit list (LRM 9.2.2.2.1), which runs nothing.
    kImplicitList,
    // A constant function call (LRM 13.4.3), which needs the value of the
    // function it calls and runs the form acting on nothing else.
    kConstantEvaluation,
    // What a process writes as it runs, which runs nothing.
    kWrites,
  };

  // A function a collecting report reached, by its name and what it ran on. The
  // name is text the program holds for as long as it runs.
  struct Visited {
    std::string_view form;
    const void* on = nullptr;

    auto operator==(const Visited&) const -> bool = default;
  };
  struct VisitedHash {
    auto operator()(const Visited& visited) const noexcept -> std::size_t;
  };

  explicit AccessReport(Purpose purpose);

  std::vector<Trigger> reached_;
  std::vector<IntrusiveList<WaitMembership>*> expiries_;
  std::vector<std::shared_ptr<void>> held_;
  // What an implicit list takes out of what was read.
  std::vector<PartOfPlace> excluded_;
  // What a process writes as it runs, which the run orders readers by.
  std::vector<PartOfStorage> written_;
  std::unordered_set<Visited, VisitedHash> visited_;
  Purpose purpose_;
  // The report of the evaluation in progress when this one's began.
  AccessReport* displaced_ = nullptr;
};

// The report of the evaluation the running execution is making, and null
// where it is making none: what an exported function called from foreign code
// reports into (LRM 35.5.3).
[[nodiscard]] auto EvaluationInProgress(RuntimeEffects& effects)
    -> AccessReport*;

// A body handed a report reads something no wait can watch yet. The body
// compiled whether or not a wait reaches it, so the design's request fails
// here, where one does (LRM 9.4.2).
[[noreturn]] void RefuseReport(std::string_view why, base::SourceLocation at);

}  // namespace lyra::runtime
