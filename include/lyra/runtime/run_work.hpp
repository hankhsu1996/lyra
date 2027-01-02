#pragma once

#include <array>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <functional>
#include <iosfwd>
#include <map>
#include <new>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/demanded_waits.hpp"
#include "lyra/runtime/joined_reactions.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/region.hpp"
#include "lyra/support/waits_on_every_input.hpp"

// Blocks of the C library, taken and given back without the allocation
// functions, and the bytes one holds as the C library made it, which is the
// same whenever it is asked. Defined in C, so the program's allocation
// functions and the runtime's own records reach the C library one way.
extern "C" auto LyraHostAllocate(std::size_t size, std::size_t alignment)
    -> void*;
extern "C" auto LyraHostBlockSize(void* block) -> std::size_t;
extern "C" void LyraHostRelease(void* block);

namespace lyra::runtime {

class PositionReaders;
class RuntimeEffects;
class Schedulable;
class Scope;
class WatchingAwaiter;
struct WaitMembership;

// What the passes of one region did over the whole run.
struct RegionWork {
  std::uint64_t passes = 0;
  // What it took off its queue and ran: activations resumed and reactions
  // evaluated.
  std::uint64_t executions_run = 0;
  // Runs of one that had already run in the same execution of a region (LRM
  // 4.5's execute_region): one begins with a pass of a region other than the
  // one last executed, or with a move of another region's events into it, and
  // the region's own passes after that continue it. The runs an order of the
  // region's work could have saved.
  std::uint64_t executions_run_again = 0;
  // Runs of one that holds a rank, which waited until nothing of a lower one
  // was left.
  std::uint64_t executions_run_by_rank = 0;
  std::uint64_t deferred_effects_run = 0;
  std::uint64_t timers_fired = 0;
};

// How many times the run did each kind of its own work, counted where the
// work is done, as a compiler counts its own. Only the build of the runtime
// shipped for counting counts anything: a count is work on every event, which a
// run nobody asked to count would otherwise pay for.
struct RunWork {
  std::uint64_t time_slots = 0;
  std::array<RegionWork, support::kRegionCount> regions{};
  std::uint64_t executions_run_at_the_occurrence = 0;
  // Each occurrence told to the waits it reaches: a write of a place, an event
  // triggered, an object expiring, the net change an interval left.
  std::uint64_t changes_told = 0;
  std::uint64_t memberships_reached = 0;
  // Those of a wait inside a process's text that nothing was stopped at, where
  // the occurrence was no event: what waits there ran, lay in a queue, was
  // suspended, or was stopped at another of its waits.
  std::uint64_t memberships_reached_while_not_waiting = 0;
  std::uint64_t executions_woken = 0;
  // How many times a process that waits for a clock's edge with others ran for
  // one, at the edge or late, which follows what changed and not how many edges
  // came (`ClockedProcesses`).
  std::uint64_t clocked_processes_run = 0;
  // How many reactions the order last ranked, and how many waits and lists of
  // waits all its rankings visited together.
  std::uint64_t reactions_ranked = 0;
  std::uint64_t ranking_visits = 0;
  // How many names' contributions the resolutions of physical nets folded,
  // summed over every resolution, which is what resolving costs.
  std::uint64_t net_names_folded = 0;
  // How many names the updates of nets that resolve under a name wrote what
  // their positions now show into, one for each run of joined positions a
  // change lies in, which is what showing a change costs.
  std::uint64_t net_names_written = 0;
  // How many values the updates of the continuous drives the run carries
  // wrote, which is what carrying a change to everything it is connected to
  // costs.
  std::uint64_t connected_values_written = 0;
  // How many procedures other than its reactions the run keeps a record of,
  // which every thread, timer and effect working for one refers to. Starting,
  // forking or deferring makes none, so this follows the design and not how
  // long it runs.
  std::uint64_t procedures_kept = 0;
  // How many reactions were made to run several processes as one, and how many
  // times the processes of one the compiler joined were run each by itself
  // instead, by why.
  std::uint64_t reactions_running_several = 0;
  std::array<std::uint64_t, kRunsApartCount> reactions_taken_apart{};
};

// What one owner of the run's work took of the run's time and memory: a
// procedure while it runs, a scope while it is built or one of its phases
// runs, a `randomize()` while a call of it is under way, and the run itself in
// between. The time is the owner's own, since what another owner ran inside it
// is charged to that one, and the memory is what it allocated, whether or not
// it is still held.
struct Usage {
  std::chrono::steady_clock::duration busy{};
  std::uint64_t bytes_allocated = 0;
};

// How many bytes the blocks the run has taken and not given back hold, counted
// on the thread charging began on, from when it began: now, as the last
// ranking of the reactions left them, and the most at any moment of a ranking
// and at any other moment. Counted from a start, so what a design holds is
// read as the difference between two runs.
struct HeldBytes {
  std::int64_t now = 0;
  std::int64_t after_ranking = 0;
  std::int64_t most_while_ranking = 0;
  std::int64_t most_while_not_ranking = 0;
  bool ranking = false;
};

// Where an uncounted allocator of any type takes its blocks: the C library
// itself, which holds nothing of the allocator's, so every allocator taking
// blocks there is this, and one made from another, whatever their types, is
// a copy of it.
struct UncountedBlocks {};

// An allocator taking blocks from the C library itself rather than through the
// allocation functions, so what the counting keeps is no part of what it
// counts, as a heap profiler keeps its own records off the heap it profiles.
template <class T>
struct UncountedAllocator : UncountedBlocks {
  using value_type = T;

  UncountedAllocator() = default;
  explicit(false) UncountedAllocator(const UncountedBlocks& blocks) noexcept
      : UncountedBlocks(blocks) {
  }

  // A block that cannot be taken fails as the C++ library's allocator does
  // ([allocator.members]), since no error Lyra reports could be built where
  // building it allocates.
  [[nodiscard]] auto allocate(std::size_t count) -> T* {
    void* const block = LyraHostAllocate(count * sizeof(T), alignof(T));
    if (block == nullptr) {
      throw std::bad_alloc();
    }
    return static_cast<T*>(block);
  }
  // The allocator requirements hand the count back with the block, and the C
  // library gives a block back by its address alone, so the count goes unread.
  void deallocate(T* block, [[maybe_unused]] std::size_t count) noexcept {
    LyraHostRelease(static_cast<void*>(block));
  }

  friend auto operator==(const UncountedAllocator&, const UncountedAllocator&)
      -> bool = default;
};

template <class Key, class Value>
using UncountedMap = std::map<
    Key, Value, std::less<>, UncountedAllocator<std::pair<const Key, Value>>>;

// One place a procedure waits on, as its text names it, and how many times it
// was woken through it.
struct InputWork {
  WatchedPlace place;
  // Whether it waits on a part of what the name stands for and not on all.
  bool on_a_part = false;
  std::uint64_t woken = 0;
};

// What one procedure the run made did: how many times one of its executions
// ran, how many times one was woken, and what it used.
struct ProcedureWork {
  ProcedureContext procedure;
  std::uint64_t runs = 0;
  // Those that told no change and scheduled no update or timer. A variable
  // nothing waits on tells none, so one that changed only such a variable is
  // among them.
  std::uint64_t told_nothing = 0;
  std::uint64_t woken = 0;
  // How many times an occurrence reached one of the waits its executions built
  // while none was stopped there.
  std::uint64_t reached_while_not_waiting = 0;
  // Of a procedure that waits at one place of its text, each place of that
  // wait, in its order. It is woken through none of them where it is carried
  // on or started again. Of one that ran with others as one and then by itself,
  // each place they all waited on and then each of its own, which begin at
  // `waits_from`.
  std::vector<InputWork, UncountedAllocator<InputWork>> inputs;
  std::size_t waits_from = 0;
  // How many times it was asked what its result rests on, how many times it
  // went from waiting for every input to being away from some, and how many
  // times each thing ended that. One that runs with others as one may go away
  // with them having never been asked itself.
  std::uint64_t asked = 0;
  std::uint64_t stopped_waiting = 0;
  std::array<std::uint64_t, kWaitsAgainCount> waited_again{};
  // Why it waits on every input throughout, which is why it is never asked;
  // none where it may be asked, where it has been away from some, and for a
  // procedure that is no static process.
  std::optional<support::WaitsOnEveryInput> waits_on_every_input;
  Usage usage;
};

// What values drawn together have to meet, by its shape alone: how wide the
// values are, how many there are and what is worked out of them, and no name
// and no constant the design states, so it may be shown to someone the design
// may not.
struct DrawKind {
  // An operation, and whether one of what it reads is a constant.
  struct Operation {
    std::string_view name;
    bool of_constant = false;

    auto operator<=>(const Operation&) const = default;
  };

  // How many of the values are of each width.
  UncountedMap<std::uint32_t, std::uint32_t> widths;
  // How many of each operation the constraints on them are.
  UncountedMap<Operation, std::uint32_t> operations;

  auto operator<=>(const DrawKind&) const = default;
};

// The draws of one kind, their work in visits of a term.
struct DrawsOfAKind {
  std::uint64_t draws = 0;
  // Those that could not give every solution an equal chance (LRM 18.5.9).
  std::uint64_t uneven = 0;
  // The most that finding the values to draw from took, which any number of
  // draws may share; 0 where another `randomize()` found them. With no draw
  // either, it was begun and never ended, its call out of work.
  std::uint64_t most_finding = 0;
  // What the draws took together, past that.
  std::uint64_t drawing = 0;
};

// What the calls of one `randomize()` the source writes did (LRM 18.6.1,
// 18.12).
struct RandomizeCallWork {
  std::uint64_t calls = 0;
  // Those that found no answer (LRM 18.6.3).
  std::uint64_t failed = 0;
  // How many times they stated their constraints: once a call, and again after
  // each step that chose what the rest waits for.
  std::uint64_t statements = 0;
  // How many bits they had left to choose at once, each call's the most any one
  // of its statements left open.
  std::uint64_t most_bits_open = 0;
  // How many diagrams of a condition's answers were built, none for a
  // condition whose diagram is still kept from an earlier draw.
  std::uint64_t diagrams_built = 0;
  std::uint64_t sat_solvers_built = 0;
  std::uint64_t sat_questions = 0;
  // The work, in visits of a term, of finding what the calls asked of their
  // constraints: what to draw from, and what has to be known before that, such
  // as which soft ones can be kept and which items of a distribution can still
  // be picked. What an earlier question found is not found again, and what a
  // call ran out of work on was never found, so neither is counted.
  std::uint64_t finding = 0;
  // Values nothing ties together are drawn apart, so a call makes several.
  UncountedMap<DrawKind, DrawsOfAKind> drawn;
  Usage usage;
};

// What a counting run keeps: its counts, the region whose execution is under
// way, the execution each thing last ran in, and what each owner of its work
// spent. The process holds one, as a compiler holds its statistics, because
// what ends has to leave it and reaches no run to do so.
struct KeptWork {
  RunWork counts;
  // How many times an update, or a statement's several at once, or a timer was
  // scheduled.
  std::uint64_t effects_scheduled = 0;
  // Of `ToldAndScheduled`, what the runs made within the one under way did
  // since it began.
  std::uint64_t done_by_runs_within = 0;
  HeldBytes held;
  std::optional<support::Region> executing;
  // Executions are numbered as they begin: this is the number of the last one,
  // and below it, for whatever has run, that of the one it last ran in, which
  // leaves nothing to clear as an execution begins. What ends takes its entry
  // with it.
  std::uint64_t execution = 1;
  std::unordered_map<
      const Schedulable*, std::uint64_t, std::hash<const Schedulable*>,
      std::equal_to<>,
      UncountedAllocator<std::pair<const Schedulable* const, std::uint64_t>>>
      last_ran_in;
  // Each procedure's work at its identity's number, so the first is the run's
  // own, which belongs to no procedure. A deque, because what is charged is an
  // entry's, which growing it must not move.
  using Procedures =
      std::deque<ProcedureWork, UncountedAllocator<ProcedureWork>>;
  Procedures procedures = Procedures(1);
  // The wait of each reader in each layout of the readers of positions, by
  // where the layout lies and in its order. One made where another lay replaces
  // it.
  UncountedMap<
      const PositionReaders*,
      std::vector<
          const WaitMembership*, UncountedAllocator<const WaitMembership*>>>
      waits_laid_out;
  // The work of the procedure that built each wait an execution stops at, which
  // the wait itself knows only while one is stopped there. One built where
  // another lay replaces it.
  UncountedMap<const WatchingAwaiter*, ProcedureWork*> waits_built;
  UncountedMap<const Scope*, Usage> scopes;
  // The scopes being built, innermost last, each with what was charged before
  // it: a scope's construction begins and ends in two calls with no frame of
  // the library spanning them.
  std::vector<
      std::pair<const Scope*, Usage*>,
      UncountedAllocator<std::pair<const Scope*, Usage*>>>
      being_built;
  // What each `randomize()` the source writes did, by the text of its place,
  // since two records of one place are two addresses.
  struct Place {
    std::string_view file;
    std::uint32_t line = 0;
    std::uint32_t column = 0;

    auto operator<=>(const Place&) const = default;
  };
  UncountedMap<Place, RandomizeCallWork> randomize_calls;
  // The one whose call is under way, the innermost, or none.
  RandomizeCallWork* randomizing = nullptr;

  // What is charged holds addresses into it, so it stays where it was made.
  KeptWork() = default;
  KeptWork(const KeptWork&) = delete;
  auto operator=(const KeptWork&) -> KeptWork& = delete;
  KeptWork(KeptWork&&) = delete;
  auto operator=(KeptWork&&) -> KeptWork& = delete;
  ~KeptWork() = default;

  // A time slot begins, and with it the slot's first execution of a region,
  // since none spans two slots.
  void SlotBegins();
  // A pass of `region` begins within an execution of `executed`, which
  // begins anew unless the last pass was within one of it too and this pass is
  // of `executed` itself.
  void PassBegins(support::Region region, support::Region executed);
  // `scheduled` runs in the pass under way, answering whether it already ran
  // in this execution of the region.
  auto RunsAgain(const Schedulable& scheduled) -> bool;
  [[nodiscard]] auto WorkOf(support::Region region) -> RegionWork&;
  // Makes the record of `procedure`, which the run has just made and numbered
  // after every other. One that ran with others as one is still the procedure
  // it was once it runs by itself, and keeps the record it has.
  void Keep(const ProcedureContext& procedure);
  [[nodiscard]] auto WorkOf(ProcedureId procedure) -> ProcedureWork&;
  // Work no procedure runs is the run's own.
  [[nodiscard]] auto WorkOf(ProcedureRef procedure) -> ProcedureWork&;
  // The work of each procedure `scheduled` runs as: of its own, or of each of
  // those a reaction runs as one, which are one in all it does, in the order
  // it runs them.
  [[nodiscard]] auto WorksOf(const Schedulable& scheduled)
      -> std::ranges::subrange<Procedures::iterator>;
  void CountWoken(const Schedulable& scheduled);
  // `wait` was built by what `procedure` runs.
  void WaitBuilt(const WatchingAwaiter& wait, ProcedureRef procedure);
  // An occurrence reached `wait` while nothing was stopped there.
  void CountReachedWhileNotWaiting(const WatchingAwaiter& wait);
  // Where a run of a procedure is counted, or of what runs as one; nowhere for
  // a reaction running several as one, which has each of them counted by
  // itself.
  [[nodiscard]] auto WorkOfRun(ProcedureId procedure) -> ProcedureWork*;
  [[nodiscard]] auto WorkOfRun(ProcedureRef procedure) -> ProcedureWork*;
  [[nodiscard]] auto WorkOfRun(const Schedulable& scheduled) -> ProcedureWork*;
  // The changes told and the effects scheduled so far, which a run of a
  // procedure that tells nothing leaves as it was.
  [[nodiscard]] auto ToldAndScheduled() const -> std::uint64_t {
    return counts.changes_told + effects_scheduled;
  }
  // What each owner used. Work no procedure runs is its scope's where it has
  // one -- what a declaration's initializer started -- and otherwise the
  // run's own.
  [[nodiscard]] auto UsageOf(ProcedureId procedure) -> Usage&;
  [[nodiscard]] auto UsageOf(ProcedureRef procedure) -> Usage&;
  [[nodiscard]] auto UsageOf(const Scope& scope) -> Usage&;
  // The same, of the procedure an execution runs as.
  [[nodiscard]] auto UsageOf(const Schedulable& scheduled) -> Usage&;
  // `scope`'s construction begins, and ends; what runs between is its own.
  void BuildingBegins(const Scope& scope);
  void BuildingEnds(const Scope& scope);
  // The reactions are ranked between the two.
  void RankingBegins();
  void RankingEnds();
  // The `randomize()` written at `at`.
  [[nodiscard]] auto WorkOf(base::SourceLocation at) -> RandomizeCallWork&;
  // The one whose call is under way, for what works only within one.
  [[nodiscard]] auto Randomizing() const -> RandomizeCallWork&;
};

[[nodiscard]] auto TheKeptWork() -> KeptWork&;

// Keeps, where the run is counted, why `procedure` waits on every input
// throughout.
void CountWaitingOnEvery(
    ProcedureRef procedure, support::WaitsOnEveryInput why);

// What the run's time and memory are charged to on this thread, and since
// when. A scheduler charges a task's time as it switches tasks, so the time
// each owner is charged is its own however owners nest, and every allocation
// is charged to the owner in force as it is made.
class Charging {
 public:
  // Charging begins, to `run`, on the thread the program starts on, and what
  // is held is kept in `held`.
  static void Begin(Usage& run, HeldBytes& held);
  // Charged to `next` from now on; answers what was charged until now.
  // Called only on the thread charging began on.
  static auto SwitchTo(Usage& next) -> Usage&;
  // `size` bytes were allocated, in a block of `block` bytes; a block of
  // `block` bytes was given back. Counted nowhere before charging begins, or
  // on another thread.
  static void Allocated(std::size_t size, std::size_t block);
  static void Released(std::size_t block);

 private:
  // Read by every allocation, so they need no initialization at run time,
  // which an allocation made before it could not wait for.
  static constinit thread_local Usage* charged_;
  static constinit thread_local HeldBytes* held_;
  static constinit thread_local std::chrono::steady_clock::time_point since_;
};

// Charges the run's time and memory to `owner` while it stands, and to what
// they were charged to before once it is left, however it is left. Built where
// `kCharges` is false it does nothing, so the library built to run pays nothing
// for the one built to count.
template <bool kCharges>
class ChargedTo {
 public:
  template <class Owner>
  explicit ChargedTo(const Owner& owner) {
    if constexpr (kCharges) {
      outer_ = &Charging::SwitchTo(TheKeptWork().UsageOf(owner));
    }
  }
  ~ChargedTo() {
    if constexpr (kCharges) {
      Charging::SwitchTo(*outer_);
    }
  }

  ChargedTo(const ChargedTo&) = delete;
  auto operator=(const ChargedTo&) -> ChargedTo& = delete;
  ChargedTo(ChargedTo&&) = delete;
  auto operator=(ChargedTo&&) -> ChargedTo& = delete;

 private:
  Usage* outer_ = nullptr;
};

// A procedure, or what runs as one, runs while it stands, however it is left:
// the run is counted, with whether it told anything, and charged to the
// procedure. A change it makes may have another run within it, and what that
// one tells is its own. Built where `kCounts` is false it does nothing, as
// `ChargedTo` does.
template <bool kCounts>
class ProcedureRunUnderWay {
 public:
  template <class Running>
  explicit ProcedureRunUnderWay(const Running& running) : charged_(running) {
    if constexpr (kCounts) {
      KeptWork& kept = TheKeptWork();
      work_ = kept.WorkOfRun(running);
      if (work_ == nullptr) {
        return;
      }
      ++work_->runs;
      before_ = kept.ToldAndScheduled();
      within_outer_before_ = std::exchange(kept.done_by_runs_within, 0);
    }
  }
  ~ProcedureRunUnderWay() {
    if constexpr (kCounts) {
      if (work_ == nullptr) {
        return;
      }
      KeptWork& kept = TheKeptWork();
      const std::uint64_t done = kept.ToldAndScheduled() - before_;
      if (done == kept.done_by_runs_within) {
        ++work_->told_nothing;
      }
      kept.done_by_runs_within = within_outer_before_ + done;
    }
  }

  ProcedureRunUnderWay(const ProcedureRunUnderWay&) = delete;
  auto operator=(const ProcedureRunUnderWay&) -> ProcedureRunUnderWay& = delete;
  ProcedureRunUnderWay(ProcedureRunUnderWay&&) = delete;
  auto operator=(ProcedureRunUnderWay&&) -> ProcedureRunUnderWay& = delete;

 private:
  ChargedTo<kCounts> charged_;
  ProcedureWork* work_ = nullptr;
  std::uint64_t before_ = 0;
  std::uint64_t within_outer_before_ = 0;
};

// A ranking of the reactions is under way while it stands, however it is left.
// Built where `kCounts` is false it does nothing, as `ChargedTo` does.
template <bool kCounts>
class RankingUnderWay {
 public:
  RankingUnderWay() {
    if constexpr (kCounts) {
      TheKeptWork().RankingBegins();
    }
  }
  ~RankingUnderWay() {
    if constexpr (kCounts) {
      TheKeptWork().RankingEnds();
    }
  }

  RankingUnderWay(const RankingUnderWay&) = delete;
  auto operator=(const RankingUnderWay&) -> RankingUnderWay& = delete;
  RankingUnderWay(RankingUnderWay&&) = delete;
  auto operator=(RankingUnderWay&&) -> RankingUnderWay& = delete;
};

// A call of the `randomize()` written at `at` is under way while it stands:
// what the run uses meanwhile is the call's, and so is what the solver does.
// Calls nest, since a hook of one may make another (LRM 18.6.2). In a build of
// the runtime that counts nothing it does nothing.
class RandomizeCallUnderWay {
 public:
  explicit RandomizeCallUnderWay(base::SourceLocation at);
  ~RandomizeCallUnderWay();

  RandomizeCallUnderWay(const RandomizeCallUnderWay&) = delete;
  auto operator=(const RandomizeCallUnderWay&)
      -> RandomizeCallUnderWay& = delete;
  RandomizeCallUnderWay(RandomizeCallUnderWay&&) = delete;
  auto operator=(RandomizeCallUnderWay&&) -> RandomizeCallUnderWay& = delete;

  // The call has stated its constraints once more, leaving `open` bits for it
  // to choose.
  void Stated(std::uint64_t open);
  // The call found no answer.
  void Failed();

 private:
  RandomizeCallWork* work_ = nullptr;
  RandomizeCallWork* around_ = nullptr;
  Usage* outer_ = nullptr;
  std::uint64_t most_open_ = 0;
};

// The file the run's options ask its statistics to be written to, the last of
// them where several do.
[[nodiscard]] auto RunStatisticsFile(std::span<const std::string> plusargs)
    -> std::optional<std::string>;

// Writes the statistics to `out` as a JSON object, read as the compiler's own
// statistics are read: its work, each kind by name, then what the run itself,
// each scope, each procedure and each `randomize()` used.
//
// What the source writes is in it once, however many instances run it: what a
// procedure is written as and where under `texts`, and what it waits on, as
// `run`'s design names it, under `waits`. A procedure is a row of numbers, its
// text, its wait and its scope by their positions in those tables, so a row is
// what that one did and nothing else. Every row is written as it is made, so
// writing holds none: it holds the texts and the waits, where each scope
// stands, and which declaration each place waited on is.
void WriteRunStatistics(
    std::ostream& out, const KeptWork& kept, RuntimeEffects& run);

}  // namespace lyra::runtime
