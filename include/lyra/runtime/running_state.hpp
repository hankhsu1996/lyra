#pragma once

#include <bit>
#include <compare>
#include <cstdint>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/application_routine_calls.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/region.hpp"

namespace lyra::abi {
struct ProcedureDescription;
}  // namespace lyra::abi

namespace lyra::runtime {

class ProgramThreads;
class Reaction;
class RuntimeProcess;
class AccessReport;
class Scope;
struct Activation;

// Where an execution woken by what it waits for is placed: in the Active region
// of its region set, in the slot the occurrence happened in, as every thread
// is; at the occurrence itself, running before the execution that made it
// occur goes on, as a callback an occurrence invokes does; or in the Observed
// region of that slot, where a property is evaluated when its clocking event
// triggers it (LRM 4.4.2.5). A covergroup's clocking event is the second: the
// group is sampled as it occurs, as though the process triggering it called
// `sample` (LRM 19.3).
enum class WakePlacement : std::uint8_t {
  kActiveRegion,
  kAtTheOccurrence,
  kObservedRegion,
};

// The region of the current slot a wake placing an execution of `regions` as
// `placement` says queues it in; none where it runs at the occurrence instead.
[[nodiscard]] constexpr auto RegionWokenIn(
    WakePlacement placement, RegionSet regions) noexcept
    -> std::optional<support::Region> {
  switch (placement) {
    case WakePlacement::kActiveRegion:
      return regions.active;
    case WakePlacement::kObservedRegion:
      return support::Region::kObserved;
    case WakePlacement::kAtTheOccurrence:
      return std::nullopt;
  }
  std::unreachable();
}

// What created a thread, which is what the standard asks before it lets process
// control act on the thread (LRM 9.7) and before it lets a function the thread
// calls schedule what takes effect after the call returns (LRM 13.4.4): both
// are allowed only of a thread an initial or always procedure created, or a
// fork of one. Code that runs on no thread -- what building the design
// evaluates, a static initialization, a deferred body -- counts as another
// construct.
enum class ThreadCreator : std::uint8_t {
  kInitialOrAlwaysProcedure,
  kAnotherConstruct,
};

// Whether an initial or always procedure, or a fork of one, created the thread
// -- the threads process control may act on (LRM 9.7) and whose function calls
// may schedule past their return (LRM 13.4.4).
[[nodiscard]] constexpr auto CreatedByInitialOrAlways(ThreadCreator creator)
    -> bool {
  switch (creator) {
    case ThreadCreator::kInitialOrAlwaysProcedure:
      return true;
    case ThreadCreator::kAnotherConstruct:
      return false;
  }
  return false;
}

// One procedure the run made, told apart from every other it made, as a task
// runtime numbers each task it spawns. Two procedures may run the same code,
// be written at the same place and be alike in every other respect, and are
// still two (LRM 9.2), so nothing the design states could stand for this; the
// run numbers each as it makes it. The default is the run's own work, which
// belongs to no procedure.
struct ProcedureId {
  std::uint64_t value = 0;

  auto operator<=>(const ProcedureId&) const -> std::strong_ordering = default;
};

// A procedure: which one it is, and how a report names it. Nothing in it
// changes once it is made, and what the procedure deferred reports for it
// after every thread running it has ended, so the run keeps each for as long
// as it runs, and whatever the procedure starts or defers -- a thread it forks,
// an action its assertion decides, an effect -- refers to it.
struct ProcedureContext {
  ProcedureId id;
  // The scope a report raised while it runs names -- a run-time warning or
  // error, the note on a slot that never settles, and a stop's or a crash's
  // ending. Borrowed, and held for the run. Null for a namespace's
  // initializer, which has no scope.
  Scope* scope = nullptr;
  // Where the source writes what it runs: a constant of the program's, which
  // lasts the whole run, and no place where no source text states one. Read
  // as it is, because the readers that cannot wait for a safe moment -- a stop
  // from outside, and a crash -- may neither allocate nor call anything that
  // does.
  base::SourceLocation written_at{};
  // What the source writes it as, a constant of the program's too. Null for
  // the run's own work and a scope's static initialization, which the source
  // writes as no procedure.
  const abi::ProcedureDescription* description = nullptr;
  // Whether it runs what a clocking event has evaluated, for every construct
  // written under the event: what one of them starts is that construct's.
  bool evaluates_a_clocking_event = false;
};

// What belongs to no procedure: the run's own work, where no scope is reported.
inline constexpr ProcedureContext kNoProcedure{};

// A procedure, in one word, as a thread, a timer or a deferred effect refers to
// the one it works for: a reaction, which the run keeps until it ends and which
// answers what procedure it is when asked; a procedure the run keeps for the
// same span, the run's own work among them; or the static initialization of a
// scope, which belongs to no procedure and reports in that scope, which lasts
// the run too. Each outlives every thread and effect referring to it, so
// copying the word is all that starting, forking or deferring asks. The low two
// bits say which, as an LLVM `PointerIntPair` keeps a tag in a pointer's
// alignment.
class ProcedureRef {
 public:
  using Kind = std::variant<const Reaction*, const ProcedureContext*, Scope*>;

  explicit ProcedureRef(const Reaction& reaction) noexcept
      : ProcedureRef(&reaction, Tag::kReaction) {
  }
  explicit ProcedureRef(const ProcedureContext& procedure) noexcept
      : ProcedureRef(&procedure, Tag::kProcedure) {
  }
  // The static initialization of `scope`.
  [[nodiscard]] static auto InitializationOf(Scope& scope) noexcept
      -> ProcedureRef {
    return {&scope, Tag::kScope};
  }

  [[nodiscard]] auto Get() const noexcept -> Kind {
    const std::uintptr_t address = word_ & ~kTagBits;
    switch (static_cast<Tag>(word_ & kTagBits)) {
      case Tag::kReaction:
        return std::bit_cast<const Reaction*>(address);
      case Tag::kProcedure:
        return std::bit_cast<const ProcedureContext*>(address);
      case Tag::kScope:
        return std::bit_cast<Scope*>(address);
    }
    std::unreachable();
  }

 private:
  enum class Tag : std::uintptr_t {
    kReaction,
    kProcedure,
    kScope,
  };
  static constexpr std::uintptr_t kTagBits = 3;

  ProcedureRef(const void* address, Tag tag) noexcept
      : word_(
            std::bit_cast<std::uintptr_t>(address) |
            static_cast<std::uintptr_t>(tag)) {
  }

  std::uintptr_t word_;
};

// The procedure `procedure` refers to.
[[nodiscard]] auto ProcedureOf(ProcedureRef procedure) noexcept
    -> ProcedureContext;
// Its number alone, the run's own for a scope's static initialization.
[[nodiscard]] auto NumberOf(ProcedureRef procedure) noexcept -> ProcedureId;

// What an execution runs in, which one it starts carries over, all but where a
// wake places it: that is chosen where an execution is started. A thread runs
// one procedure, except the thread the final procedures are called from, which
// takes on each one's of these as it calls it (LRM 9.2.3).
struct ExecutionContext {
  ProcedureRef procedure{kNoProcedure};
  // The region set the execution is placed in, which is the one its thread
  // started in, whatever the code it runs was declared in (LRM 24.3.1, 24.5).
  RegionSet regions = kActiveRegionSet;
  // Where it is placed once a wait it stops at is satisfied.
  WakePlacement wake = WakePlacement::kActiveRegion;
  // The program whose initial procedure the thread originates in, which a
  // `$exit` it calls ends (LRM 24.7). Borrowed, and held for the run. Null for
  // every other execution.
  ProgramThreads* program = nullptr;
  // What created the thread the execution belongs to, which a fork carries on
  // to the threads it starts (LRM 9.7, 13.4.4).
  ThreadCreator creator = ThreadCreator::kAnotherConstruct;
  // The dialect of the `always_comb` or `always_latch` it runs (LRM 9.2.2.2,
  // 9.2.2.3), which that procedure's wait states as the procedure begins:
  // where its updates are told per interval, each run of it is an interval.
  // None for an execution of anything else, which is every execution one
  // starts.
  std::optional<support::CombinationalUpdates> combinational_updates =
      std::nullopt;

  // The context of the run's own work, which belongs to no procedure and runs
  // in the design's region set.
  [[nodiscard]] static auto OfTheRun() -> ExecutionContext {
    return ExecutionContext{};
  }

  // The context of a root thread of `program`, whose initial procedure it is,
  // and so of every thread it starts (LRM 24.3, 24.7).
  [[nodiscard]] auto InProgram(ProgramThreads& program) const
      -> ExecutionContext {
    ExecutionContext root = *this;
    root.program = &program;
    return root;
  }

  // The context of an execution this one starts: placed in this one's region
  // set and woken as every thread is.
  [[nodiscard]] auto ForStarted() const -> ExecutionContext {
    ExecutionContext started = *this;
    started.wake = WakePlacement::kActiveRegion;
    started.combinational_updates = std::nullopt;
    return started;
  }

  // The same for an execution of no lineage, which is no thread a `$exit`
  // ends (LRM 24.7) and none a procedure created.
  [[nodiscard]] auto WithoutLineage() const -> ExecutionContext {
    ExecutionContext detached = ForStarted();
    detached.program = nullptr;
    detached.creator = ThreadCreator::kAnotherConstruct;
    return detached;
  }

  // The same, for one woken at the occurrence it waits for.
  [[nodiscard]] auto WokenAtTheOccurrence() const -> ExecutionContext {
    ExecutionContext observing = WithoutLineage();
    observing.wake = WakePlacement::kAtTheOccurrence;
    return observing;
  }

  // Whether it runs an `always_comb` or `always_latch` told each change of
  // what it reads (LRM 9.2.2.2).
  [[nodiscard]] auto RunsCombinationalLogicPerChange() const -> bool {
    if (!combinational_updates.has_value()) {
      return false;
    }
    switch (*combinational_updates) {
      case support::CombinationalUpdates::kPerChange:
        return true;
      case support::CombinationalUpdates::kPerInterval:
        return false;
    }
    return false;
  }

  // Whether it runs one told the net change of an interval, so each run of it
  // is an interval (LRM 9.2.2.2).
  [[nodiscard]] auto RunsCombinationalLogicPerInterval() const -> bool {
    if (!combinational_updates.has_value()) {
      return false;
    }
    switch (*combinational_updates) {
      case support::CombinationalUpdates::kPerChange:
        return false;
      case support::CombinationalUpdates::kPerInterval:
        return true;
    }
    return false;
  }
};

// The generator what runs draws from: one that exists, or that of a reaction
// being evaluated, which is made the first time it is drawn from, since most
// static processes never draw.
class GeneratorInForce {
 public:
  GeneratorInForce() = default;
  explicit GeneratorInForce(DrawRng& generator) : generator_(&generator) {
  }

  [[nodiscard]] auto Get() -> DrawRng& {
    if (generator_ == nullptr) [[unlikely]] {
      generator_ = &GeneratorOf(*drawn_for_);
    }
    return *generator_;
  }

  // The generator of `evaluated`, made where first drawn from.
  void DrawFor(Reaction& evaluated) noexcept {
    generator_ = nullptr;
    drawn_for_ = &evaluated;
  }

  // `generator` from here on: a reaction's process made while it runs holds
  // the reaction's generator from then on.
  void DrawFrom(DrawRng& generator) noexcept {
    generator_ = &generator;
  }

 private:
  // The generator of `reaction`, made now where it has none.
  [[nodiscard]] static auto GeneratorOf(Reaction& reaction) -> DrawRng&;

  DrawRng* generator_ = nullptr;
  Reaction* drawn_for_ = nullptr;
};

// What is in force while something runs. Five things are: the generator a
// randomization call draws from (LRM 18.14), the calls it is in of bodies that
// hold disable targets (LRM 9.6.2), the DPI-C import calls it is inside (LRM
// 35.5.3), the evaluation of a waited expression it is making, whose report an
// exported function foreign code calls reports into (LRM 9.4.2), and whether it
// ended the run (LRM 20.2). None is ever handed to the code that reads it -- a
// subroutine body is compiled once and reached from more than one runner, so
// each is read from whatever is running rather than passed in.
//
// A thread of frames owns one for its whole life, so two foreign calls
// suspended on different threads never share a chain. An evaluation of a
// reaction takes one the run keeps for each evaluation going on at once, since
// nothing of it outlives the evaluation, and code that runs on no thread holds
// one for its single run, which is why this is not state of a process: a
// variable declaration assignment runs before any procedure starts (LRM 10.5,
// 26.2), and a `$strobe` argument is evaluated after every process of its time
// step has run (LRM 21.2.2), and both can reach every one of them.
//
// The generator is not among what this owns. A process's is the generator of
// the object the process is, which its `srandom()` seeds (LRM 18.13.3), so it
// survives a suspension with the process; code on no thread keeps its own
// beside this. A reaction's is made the first time it is drawn from.
struct RunningState {
  // What runs draws from `generator`, and an object it makes takes the next
  // split of `object_seeds` where there is one -- a static initializer's
  // object is seeded from its instance's initialization RNG (LRM 18.14.1) --
  // and of `generator` otherwise, as a thread seeds the objects it makes.
  RunningState(DrawRng& generator, InitializationRng* object_seeds)
      : generator(generator), object_seeds(object_seeds) {
  }
  // What one evaluation of a reaction holds, which is no static initializer.
  RunningState() : object_seeds(nullptr) {
  }
  RunningState(const RunningState&) = delete;
  auto operator=(const RunningState&) -> RunningState& = delete;
  RunningState(RunningState&&) = delete;
  auto operator=(RunningState&&) -> RunningState& = delete;
  ~RunningState() = default;

  // Holds what an evaluation of `evaluated` begins with. An evaluation ends
  // every call it made, of the design's bodies and of foreign code, so
  // only what it draws from and whether it ended the run are set afresh.
  void BeginEvaluationOf(Reaction& evaluated) noexcept {
    generator.DrawFor(evaluated);
    ended_the_run = false;
  }

  // The generator of an object made now (LRM 18.14.1).
  [[nodiscard]] auto ObjectGenerator() -> DrawRng {
    return object_seeds != nullptr ? object_seeds->Split()
                                   : generator.Get().Split();
  }

  // The generator of work handed over now to run where no thread runs it -- a
  // `$strobe`'s arguments, the wait of an update due on an event, an
  // assertion's action. It depends only on what runs and how many it has handed
  // over, so the order other threads run in does not move it (LRM 18.14.2), and
  // handing it over moves nothing what runs draws next (LRM 18.14).
  [[nodiscard]] auto HandOff() -> DrawRng {
    return generator.Get().HandOff();
  }

  GeneratorInForce generator;
  // Null where an object takes its generator from `generator`.
  InitializationRng* object_seeds;
  // The innermost call it is in of a body that holds disable targets, null
  // where it is in none.
  CancellableActivation* innermost = nullptr;
  ApplicationRoutineCalls application_calls;
  // Null where no evaluation is in progress.
  AccessReport* evaluation_report = nullptr;
  // Whether this ended the run -- by a task that ends it, by a `vpi_control`
  // carried out as an application routine returned, or by an error that ended
  // it -- so it leaves at the next point that asks, and nothing of the design
  // runs in it again (LRM 20.2). Unlike a disable or a kill, it puts no foreign
  // frame beneath it in the disabled state (LRM 35.9), since the run does not
  // go on past it.
  bool ended_the_run = false;
};

// What is running: the frames of a coroutine's thread, a reaction's
// evaluation, a process whose body is called to its end, or code on no thread.
enum class RunnerKind : std::uint8_t {
  kCoroutineThread,
  kReaction,
  kCalledProcess,
  kNoThreadRun,
};

// What is running. The runtime holds one at a time, and the code running reads
// from it what is in force, what it runs in and the process it is (LRM 9.5).
// Each is installed where it starts to run, and one that can start inside
// another puts back what it displaced where it stops, so a run started inside
// another -- a frame a reaction's pass starts, code on no thread an effect
// enters -- leaves the outer one in place on its return. A reaction's pass
// alone, which the engine's loop calls with nothing around it, has nothing to
// put back.
//
// The kinds are fixed, and one stands for every static process, so it states
// which it is in a byte rather than through a table of functions, as an LLVM
// value states its subclass, and each entry below is answered by that byte.
class Runner {
 public:
  Runner(const Runner&) = delete;
  auto operator=(const Runner&) -> Runner& = delete;
  Runner(Runner&&) = delete;
  auto operator=(Runner&&) -> Runner& = delete;

  [[nodiscard]] auto Kind() const noexcept -> RunnerKind {
    return kind_;
  }

  // What is in force while it runs.
  [[nodiscard]] auto State() -> RunningState&;
  // What it runs in: its region set, its procedure, what created its thread.
  // A value, since a reaction holds only what tells it apart from the
  // reactions written alike and answers the rest from what they share.
  [[nodiscard]] auto Context() const noexcept -> ExecutionContext;
  // Its region set alone, which every nonblocking assignment reads for the
  // region its update lands in.
  [[nodiscard]] auto Regions() const noexcept -> RegionSet;
  // The procedure it works for alone, which every effect it defers names as
  // its maker, and which a run stopped from outside and a crash's report read,
  // so it may not throw.
  [[nodiscard]] auto Procedure() const noexcept -> ProcedureRef;
  // The process it runs as, where that has an object: none for code on no
  // thread, and none yet for a reaction or a called process the language has
  // not asked about.
  [[nodiscard]] auto ProcessIfMade() -> RuntimeProcess*;
  // The same, its object made now where the language asks for it.
  [[nodiscard]] auto Process() -> RuntimeProcess*;
  // The activation of its process's own body, where that body holds a disable
  // target and the process is a static one, whose activation its instance
  // keeps. None for everything else, each call it is in standing for itself.
  [[nodiscard]] auto OwnActivation() -> CancellableActivation*;

  // Whether a departure may have been made due for it since it was last found
  // to owe none (LRM 9.6.2, 9.7, 20.2). Whatever makes one due -- a disable of
  // a target it is inside, its termination, its ending the run -- sets this on
  // what owes it, so a point where it regains control asks in full only where
  // this is set, and an answer of none clears it. It is a reason to ask and
  // never the answer, since what was due may have been taken meanwhile, and
  // which of its activations a departure lands in is known only by asking.
  [[nodiscard]] auto DepartureMayBeDue() const -> bool {
    return departure_may_be_due_;
  }
  void MarkDepartureMayBeDue() {
    departure_may_be_due_ = true;
  }
  void ForgetDepartureMark() {
    departure_may_be_due_ = false;
  }

 protected:
  // Nothing is ever destroyed through this class, since whatever holds one
  // holds what it is.
  explicit Runner(RunnerKind kind) : kind_(kind) {
  }
  ~Runner() = default;

 private:
  RunnerKind kind_;
  bool departure_may_be_due_ = false;
};

// What the design's code runs in where no thread runs it: what building the
// design evaluates, such as the bound of a generate loop (LRM 27.4), and a
// static initialization, both before any procedure starts, and a deferred body
// that evaluates what the source wrote once its region runs it. It answers what
// the code asks of what is running as a process answers it, from state of its
// own, and carries what it displaced so that leaving restores whatever was
// running before. Its place never moves, since its state draws from the
// generator beside it.
class NoThreadRun final : public Runner {
 public:
  NoThreadRun(
      DrawRng generator, InitializationRng* object_seeds,
      const ExecutionContext& context, Runner* displaced)
      : Runner(RunnerKind::kNoThreadRun),
        context_(context),
        generator_(generator),
        state_(generator_, object_seeds),
        displaced_(displaced) {
  }
  NoThreadRun(const NoThreadRun&) = delete;
  auto operator=(const NoThreadRun&) -> NoThreadRun& = delete;
  NoThreadRun(NoThreadRun&&) = delete;
  auto operator=(NoThreadRun&&) -> NoThreadRun& = delete;
  ~NoThreadRun();

  [[nodiscard]] auto State() -> RunningState& {
    return state_;
  }
  [[nodiscard]] auto Context() const noexcept -> ExecutionContext {
    return context_;
  }

  // What was running before this started, none where nothing was.
  [[nodiscard]] auto Displaced() const -> Runner* {
    return displaced_;
  }

 private:
  ExecutionContext context_;
  DrawRng generator_;
  RunningState state_;
  Runner* displaced_;
};

// What a deferred body that evaluates what the source wrote takes where it is
// made, to run in once its region runs it: the context an execution of no
// lineage started there would run in, and the generator what runs there hands
// over to it. It holds nothing of the execution that made it, which may have
// ended by then.
struct NoThreadContext {
  // Takes the body on as what runs on no thread in the runtime attached to
  // this thread, until the effect running the body returns.
  void Enter() const;

  ExecutionContext context;
  DrawRng generator{RandomSeed{0}};
};

}  // namespace lyra::runtime
