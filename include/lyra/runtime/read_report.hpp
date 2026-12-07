#pragma once

#include <cstdint>
#include <memory>
#include <span>
#include <string_view>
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
// variables it declares, and has the functions it calls do the same; the list
// excludes the last two.
//
// A constant function call hands one too (LRM 13.4.3), into which nothing is
// stated: it tells each function it reaches that the call is a constant
// function call, so the function runs the form such a call runs.
class ReadReport {
 public:
  // The one a waited evaluation (LRM 9.4.2) hands each function it calls,
  // nothing stated into it yet.
  [[nodiscard]] static auto ForWaitedEvaluation() -> ReadReport;
  // The same for a procedure's implicit list (LRM 9.2.2.2.1), which no
  // evaluation makes: a function called to report into it states what it reads
  // and never runs, so collecting the list does nothing the procedure would
  // not.
  [[nodiscard]] static auto ForImplicitList() -> ReadReport;
  // The one a constant function call hands each function it calls (LRM
  // 13.4.3), into which nothing is stated: a function handed it runs the body
  // such a call runs, acting on nothing but its value.
  [[nodiscard]] static auto ForConstantEvaluation() -> ReadReport;

  ReadReport(const ReadReport&) = delete;
  auto operator=(const ReadReport&) -> ReadReport& = delete;
  ReadReport(ReadReport&&) noexcept;
  auto operator=(ReadReport&&) noexcept -> ReadReport&;
  ~ReadReport();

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

  // A place an implicit list excludes (LRM 9.2.2.2.1): one a body writes, or a
  // static variable it declares, whole. Which part of it and which bits of
  // that part, as a read names them. Only a body collecting into an implicit
  // list states these.
  void Exclude(
      WatchedPlace place, std::span<const std::int64_t> steps,
      std::int64_t first, std::int64_t count);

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

  // Whether a function collecting into an implicit list goes on to state what
  // it reads and has its callees do the same: one or zero, the carrier a
  // machine answer crosses as. The functions nest as deep as their calls, and
  // a cycle of calls would nest without end, so past a bound they stop: every
  // function past it is one a shallower level of the same cycle already
  // stated.
  auto Enter() -> std::int64_t;
  void Leave();

  // Whether a function handed this report runs its body, one or zero: one
  // handed it by a waited evaluation or a constant function call does, the
  // evaluation needing its value, and one collecting into an implicit list
  // does not, since nothing the procedure would not do may happen to collect
  // it.
  [[nodiscard]] auto RunsTheBody() const -> std::int64_t;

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

  // Leaves the report empty for the evaluation after, keeping its storage. The
  // objects what was reached lies in are held only until the wait has enrolled
  // on it, since a wait watching an object does not refer to it (LRM 8.29), so
  // this lets them go.
  void Clear() noexcept;

  // The implicit list, once settled.
  [[nodiscard]] auto ImplicitList() const -> std::span<const Trigger> {
    return reached_;
  }

 private:
  // A part of a place an implicit list excludes, which no wait watches.
  struct Excluded {
    Observable* place = nullptr;
    VariablePart part;
  };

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
  };

  explicit ReadReport(Purpose purpose);

  std::vector<Trigger> reached_;
  std::vector<IntrusiveList<WaitMembership>*> expiries_;
  std::vector<std::shared_ptr<void>> held_;
  std::vector<Excluded> excluded_;
  std::int64_t depth_ = 0;
  Purpose purpose_;
  // The report of the evaluation in progress when this one's began.
  ReadReport* displaced_ = nullptr;
};

// The report of the evaluation the running execution is making, and null
// where it is making none: what an exported function called from foreign code
// reports into (LRM 35.5.3).
[[nodiscard]] auto EvaluationInProgress(RuntimeEffects& effects) -> ReadReport*;

// A body handed a report reads something no wait can watch yet. The body
// compiled whether or not a wait reaches it, so the design's request fails
// here, where one does (LRM 9.4.2).
[[noreturn]] void RefuseReport(std::string_view why, base::SourceLocation at);

}  // namespace lyra::runtime
