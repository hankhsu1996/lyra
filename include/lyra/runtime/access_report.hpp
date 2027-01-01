#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <unordered_set>
#include <vector>

#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/trigger.hpp"

namespace lyra::abi {
struct AccessSummary;
struct StaticPrefix;
}  // namespace lyra::abi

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
// it excludes as well as what is read. Nothing runs to collect it: the
// compiler states a summary of what each body accesses as a constant -- what
// its text reads, what it writes, the static variables it declares and the
// functions it calls -- and the list is read off the procedure's constant and
// each one its calls reach, each once on each thing it runs on; the list
// excludes the writes and the statics. What a continuous assignment waits for
// is read off its constant the same way, each part its text reads on its own
// (LRM 4.9.1).
//
// A constant function call hands one too (LRM 13.4.3), into which nothing is
// stated: it tells each function it reaches that the call is a constant
// function call, so the function runs the form such a call runs.
//
// What a static process writes is read into one as well, off the same
// constants: what it writes as it runs, which orders the reactions those writes
// reach after it (`ReactionOrder`), a nonblocking write not among it, since its
// update lands in a region of its own (LRM 4.4.2.4). So is everything a process
// uses, whichever way it lands, which says when running the process again would
// do again what it did (`ClockedProcesses`).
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

  // What a body uses that does nothing but read storage and schedule
  // nonblocking updates. Run again with none of it acted on, such a body
  // schedules the same updates again.
  struct BodyUses {
    // Every place it reads or writes, each once, in the order of their
    // addresses.
    std::vector<Observable*> places;
    // Of them, each part a nonblocking assignment writes, all of it or
    // somewhere inside.
    std::vector<PartOfPlace> scheduled;
  };

  // The one a waited evaluation (LRM 9.4.2) hands each function it calls,
  // nothing stated into it yet.
  [[nodiscard]] static auto ForWaitedEvaluation() -> AccessReport;
  // The implicit list of the procedure whose body `summary` states, run on `on`
  // (LRM 9.2.2.2.1), which no evaluation makes: it is read off what each body
  // states it accesses, and nothing runs, so collecting the list does nothing
  // the procedure would not.
  [[nodiscard]] static auto ImplicitListOf(
      const abi::AccessSummary* summary, const void* on) -> AccessReport;
  // What the body `summary` states, run on `on`, itself reads, each read a leaf
  // of its own, in the order it states them.
  [[nodiscard]] static auto ReadsOf(
      const abi::AccessSummary* summary, const void* on) -> AccessReport;
  // The one a constant function call hands each function it calls (LRM
  // 13.4.3), into which nothing is stated: a function handed it runs the body
  // such a call runs, acting on nothing but its value.
  [[nodiscard]] static auto ForConstantEvaluation() -> AccessReport;
  // The one the run reads what a process writes into, which no evaluation
  // makes either, and of which only what is written is read back.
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

  // An object a property is read on, which one event source covers whole (LRM
  // 9.4.2). One nothing owns yet is being constructed by this evaluation,
  // which a later one constructs afresh, so it is not watched.
  void AddObject(GcObject* object);

  // An object a weak reference answered (LRM 8.30.3), whose expiry changes
  // what the reference answers: `expiry` is where the object tells it, and
  // `referent` holds the object until the wait has enrolled there.
  void AddExpiry(
      IntrusiveHList<WaitMembership>& expiry, std::shared_ptr<void> referent);

  // What the body `summary` states, run on `on` -- what it runs on, or null
  // where it runs on nothing -- as this report's purpose asks, and the same of
  // each function its calls reach, on what each is called on. An implicit list
  // is told what each reads, and excludes the static variables each declares
  // and each part it writes all of, as it runs or as a nonblocking assignment
  // lands, and is not told what one reached through a call in an assertion's
  // action block reads; what a process writes is told each part written as the
  // body runs. What a body states is fixed by its text and what it runs on, so
  // one reached again on the same thing, by a cycle of calls or by another
  // path, adds nothing, and collecting costs what the bodies reached state
  // rather than how many paths reach them. A body reading what no wait can
  // watch yet refuses a report that asks what it reads, and adds nothing to one
  // that does not. A trampoline states what the body it enters does.
  void ReportAccesses(const abi::AccessSummary* summary, const void* on);

  // The cells the text of a body a waited evaluation runs reads, which it
  // states as it is entered, before its statements state what they reach
  // through a handle; or its refusal, where it reads what no wait can watch
  // yet. A trampoline states the cells of the body it enters.
  void ReportCellsRead(const abi::AccessSummary* summary, const void* on);

  // What the body `summary` states, run on `on`, uses with each function its
  // calls reach, read off the same constants with nothing run. None where one
  // of them does not state that it does nothing else, a write lands as they
  // run, or a place they name is one that tells nobody before it changes.
  [[nodiscard]] static auto UsesOf(
      const abi::AccessSummary* summary, const void* on)
      -> std::optional<BodyUses>;

  // A part of a variable a body writes: the place its text names the variable
  // by, and the part as the body's summary states it, which stays a fact of the
  // class however many instances run the body.
  struct PartOfVariable {
    WatchedPlace place;
    const abi::StaticPrefix* prefix = nullptr;
  };
  // Each part of a variable the body `summary` states, run on `on`, writes as
  // it runs, or writes somewhere inside, once each, with nothing run. What it
  // gives a net is not among them.
  [[nodiscard]] static auto PartsOfVariablesWritten(
      const abi::AccessSummary& summary, void* on)
      -> std::vector<PartOfVariable>;
  // What to watch, for any change, of the part `prefix` states for `on`.
  [[nodiscard]] static auto LeafOf(const abi::StaticPrefix& prefix, void* on)
      -> Trigger;

  // Every part stated written, all of it or somewhere inside.
  [[nodiscard]] auto Written() const -> std::span<const PartOfStorage> {
    return written_;
  }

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

  // The places it watches -- what a waited evaluation reached, once settled, an
  // implicit list, or what a body reads -- and the objects whose expiry a
  // waited evaluation watches.
  [[nodiscard]] auto Reached() const -> std::span<const Trigger> {
    return reached_;
  }
  [[nodiscard]] auto Expiries() const
      -> std::span<IntrusiveHList<WaitMembership>* const> {
    return expiries_;
  }

  // Leaves the report empty for whatever is stated into it next, keeping its
  // storage. The objects what was reached lies in are held only until the wait
  // has enrolled on it, since a wait watching an object does not refer to it
  // (LRM 8.29), so this lets them go.
  void Clear() noexcept;

 private:
  [[nodiscard]] auto CollectsAList() const -> bool;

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

  // Every part the text of the body `summary` states, run on `on`, reads.
  void AddReads(const abi::AccessSummary& summary, const void* on);

  // The part `steps` reach from `place`, and which positions of it.
  static auto PartAt(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count) -> VariablePart;

  // A part of a place a body reads whose value no write can say has changed --
  // one inside a value whose type states no parts, or one reached through a
  // reference -- with `part`, the observation of that part's value, which its
  // leaf compares at each candidacy (LRM 9.4.2).
  void AddCompared(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count, Observation part);

  // A part an implicit list takes out of what was read that no write of the
  // pass lands on as it runs: a static variable a body declares, whole, or the
  // target of a nonblocking assignment.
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

  // What the evaluation handing this report on to each function it calls is.
  enum class Purpose : std::uint8_t {
    // A waited evaluation (LRM 9.4.2), which needs the value of the function
    // it calls and so runs it.
    kWaitedEvaluation,
    // A procedure's implicit list (LRM 9.2.2.2.1), which runs nothing.
    kImplicitList,
    // What one body reads, which runs nothing and follows no call.
    kReads,
    // A constant function call (LRM 13.4.3), which needs the value of the
    // function it calls and runs the form acting on nothing else.
    kConstantEvaluation,
    // What a process writes as it runs, which runs nothing.
    kWrites,
  };

  // A body a collecting report reached, by the summary of what it accesses,
  // what it ran on, and whether through a call in an action block, since one
  // reached so states less than one reached otherwise.
  struct Visited {
    const abi::AccessSummary* summary = nullptr;
    const void* on = nullptr;
    bool in_action = false;

    auto operator==(const Visited&) const -> bool = default;
  };
  struct VisitedHash {
    auto operator()(const Visited& visited) const noexcept -> std::size_t;
  };

  explicit AccessReport(Purpose purpose);

  // `ReportAccesses` of a body reached, where `in_action`, through a call in
  // the action block of an immediate assertion.
  void ReportBody(
      const abi::AccessSummary* summary, const void* on, bool in_action);

  // Adds to `uses` what the body `summary` run on `on` uses, each place as
  // often as it is stated, and answers whether that is all there is to running
  // it. `visited` holds the bodies calls reached already, and `steps` the steps
  // of one part.
  [[nodiscard]] static auto AddUses(
      BodyUses& uses, std::unordered_set<Visited, VisitedHash>& visited,
      std::vector<std::int64_t>& steps, const abi::AccessSummary* summary,
      const void* on) -> bool;

  std::vector<Trigger> reached_;
  std::vector<IntrusiveHList<WaitMembership>*> expiries_;
  std::vector<std::shared_ptr<void>> held_;
  // What an implicit list takes out of what was read.
  std::vector<PartOfPlace> excluded_;
  // What a process writes as it runs, which the run orders readers by.
  std::vector<PartOfStorage> written_;
  std::unordered_set<Visited, VisitedHash> visited_;
  // The steps of the part being told, kept from one part to the next.
  std::vector<std::int64_t> steps_;
  Purpose purpose_;
  // The report of the evaluation in progress when this one's began.
  AccessReport* displaced_ = nullptr;
};

// The report of the evaluation the running execution is making, and null
// where it is making none: what an exported function called from foreign code
// reports into (LRM 35.5.3).
[[nodiscard]] auto EvaluationInProgress(RuntimeEffects& effects)
    -> AccessReport*;

// The observation of the compared part at `index` a body makes on the object
// it runs on, stored where the library asked for it, in a sequence that is the
// library's, handed over erased, since one signature serves every body.
void StoreObservation(
    void* observations, std::int64_t index, Observation observation);

}  // namespace lyra::runtime
