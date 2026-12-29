#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <limits>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/hierarchical_name.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/value_dump.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

class RuntimeEffects;
class Scope;

// The value dump of a run (LRM 21.7): the one file the design's `$dump*` tasks
// act on, and what the run's own options ask of it. The options are plusargs
// the program reads, so a program built once is dumped any way without being
// built again:
//
//   +lyra+dump=<file>                   the file, its format by its extension
//   +lyra+dump+scope=<path>[:<levels>]  an instance and levels below it, or a
//                                       variable; repeatable, none being the
//                                       whole design
//   +lyra+dump+window=<from>:<to>       a stretch of time, each end a number
//                                       and a unit (`2200ns`); repeatable
//   +lyra+dump+force                    the options decide alone, and the
//                                       design's own `$dump*` tasks do nothing
//   +lyra+dump+none                     nothing is dumped at all
//
// What the design's tasks state wins over the options where both state it,
// as the options are the run's defaults; `force` and `none` reverse that.
//
// Beside it are the extended dumps of ports the design's `$dumpports` tasks
// open, one a file (LRM 21.7.3); `force` and `none` turn those off as well.
class ValueDumps {
 public:
  explicit ValueDumps(std::span<const std::string> plusargs);
  ValueDumps(const ValueDumps&) = delete;
  auto operator=(const ValueDumps&) -> ValueDumps& = delete;
  ValueDumps(ValueDumps&&) = delete;
  auto operator=(ValueDumps&&) -> ValueDumps& = delete;
  ~ValueDumps();

  // The run has bound its design and fixed its precision: a dump the options
  // ask for, which the design does not take over, starts at time zero or where
  // its window opens. From here each ending the process can act on finishes
  // the dumps, save a crash after a stop's cut and an ending on another thread
  // the design's thread never lets go of its output for.
  void Begin(RuntimeEffects& runtime, Scope& root, std::int8_t precision_power);
  // The time a window next opens or closes at, or the last there is where none
  // does. No event of the queue stands for it, since an event would keep the
  // simulation going to a time the design has nothing at.
  [[nodiscard]] auto NextWindowEdge() const noexcept -> SimTime {
    return next_edge_ < edges_.size() ? edges_[next_edge_].at
                                      : std::numeric_limits<SimTime>::max();
  }
  // Opens and closes each window that does so at the current time, once the
  // design does nothing more at it.
  void ActOnWindowEdges();
  // Has the time step under way do so as it ends.
  void ActOnWindowEdgesAsTheStepEnds();
  // The run is over. Ends every file, reporting a failure to write one, and
  // says which of the options' windows never opened.
  void End();

  // LRM 21.7.1.1.
  void DumpFile(const value::String& name);
  // LRM 21.7.1.2: `levels` of the design from its tops, an instance and
  // `levels` below it, or one variable, by the trigger a wait for a change of
  // it enrols; 0 levels is every level.
  void DumpVarsLevels(std::int64_t levels);
  void DumpVarsOf(std::int64_t levels, Scope& instance);
  void DumpVarsOfVariable(const Trigger& variable);
  // LRM 21.7.1.3 - 21.7.1.6.
  void DumpOff();
  void DumpOn();
  void DumpAll();
  void DumpLimit(std::int64_t bytes);
  void DumpFlush();

  // LRM 21.7.3.1: the ports of `instance` go to the file `name`, which every
  // instance a `$dumpports` call names shares.
  void DumpPortsOf(Scope& instance, const value::String& name);
  // LRM 21.7.3.2 - 21.7.3.5, each acting on the file `name`, or on every one
  // where the name is empty: no file a `$dumpports` opens has an empty name.
  void DumpPortsOff(const value::String& name);
  void DumpPortsOn(const value::String& name);
  void DumpPortsAll(const value::String& name);
  void DumpPortsLimit(std::int64_t bytes, const value::String& name);
  void DumpPortsFlush(const value::String& name);

 private:
  // Every dump's writer is asked to write each time step recorded and end the
  // file at `at`, and is then waited on.
  void BeginFinishingAtEnding(SimTime at) noexcept;
  void AwaitFinishedAtEnding() noexcept;
  friend void BeginFinishingDumps(SimTime at) noexcept;
  friend void AwaitFinishedDumps() noexcept;

  struct NamedScope {
    std::string path;
    std::int64_t levels;
  };
  // The time the window an option wrote as `window` opens or closes at.
  struct WindowEdge {
    SimTime at;
    bool opens;
    std::string_view window;
  };

  // Whether the design's own `$dump*` tasks act, which `force` and `none`
  // turn off.
  [[nodiscard]] auto DesignActs() const -> bool {
    return !force_ && !none_;
  }
  // The `$dumpvars` of the design, made at the time its first call ran: the
  // dump starts at the end of that time step (LRM 21.7.1.2).
  void Select(SimTime now);
  // Has `act` act on the dump the design's tasks control: at once where it
  // has started, and where the `$dumpvars` starting it ran in this time step,
  // once it starts at the end of the step.
  template <typename Act>
  void OnceStarted(Act act);
  // The file the dump is written to: what the options force, or what the
  // design names, or what the options name, or the default.
  [[nodiscard]] auto DumpFileName() const -> std::string;
  // Starts the dump of `file`, which the call at `asked_at` asked for, or the
  // run's own options where that names no place.
  void Start(
      const std::string& file, base::SourceLocation asked_at, SimTime now,
      const DumpSelection& selection);
  // Starts the dump the options ask for, at the current time, unless the
  // design's own `$dumpvars` has run by now and so starts the dump itself.
  void StartFromOptions();
  [[nodiscard]] auto OptionSelection() -> DumpSelection;
  // Adds what `name` names to `selection`, an instance with `levels` below it;
  // whether it names something a dump records.
  [[nodiscard]] auto SelectNamed(
      DumpSelection& selection, const HierarchicalName& name,
      std::int64_t levels) -> bool;
  // Adds the design from its tops to `selection`: each top and `levels`
  // below it, and every package and compilation unit's scope beside them,
  // whole.
  void SelectFromTops(DumpSelection& selection, std::int64_t levels);
  // The identity a dump finds the variable `declared` states under `name` by,
  // none where it states none: a variable of the instance `instance`, or,
  // where that is none, one a package keeps.
  [[nodiscard]] auto FindVariable(
      Scope* instance, const abi::ScopeDeclarations& declared,
      std::span<const NamePart> name) -> const void*;
  // Has `act` act on each dump of ports `name` names: at once on one that has
  // started, and on one whose `$dumpports` ran in this time step once it
  // starts at the end of the step.
  template <typename Act>
  void OnEachPortDump(const value::String& name, Act act);

  // One file of ports, what it records, and the bound it is given before it
  // starts.
  struct PortDump {
    std::string file;
    PortSelection selection;
    std::optional<std::uint64_t> limit;
    std::unique_ptr<ValueDump> dump;
  };

  std::optional<std::string> option_file_;
  std::vector<NamedScope> option_scopes_;
  std::vector<std::string> option_windows_;
  bool force_ = false;
  bool none_ = false;

  RuntimeEffects* runtime_ = nullptr;
  Scope* root_ = nullptr;
  std::int8_t precision_power_ = kDefaultTimePrecisionPower;
  std::optional<std::string> design_file_;
  DumpSelection design_selection_;
  std::optional<SimTime> design_selected_at_;
  std::optional<std::uint64_t> limit_;
  // The windows' edges in the order they are acted on, and the first not acted
  // on yet.
  std::vector<WindowEdge> edges_;
  std::size_t next_edge_ = 0;
  // How many windows are open. The dump is on while any is, and all along where
  // the options name none.
  std::size_t windows_open_ = 0;
  // Every dump is reached by an ending, so what holds them changes only in an
  // output operation.
  std::unique_ptr<ValueDump> dump_;
  // A file of ports keeps its place as more are added, which work deferred to
  // the end of the time step finds it by.
  std::deque<PortDump> port_dumps_;
  std::optional<SimTime> ports_selected_at_;
};

// The entries generated code calls, each acting on the run's value dump (LRM
// 21.7.1). A `$dumpvars` naming an instance hands that instance, and one
// naming a variable the trigger a wait for a change of it enrols.
void DumpFile(
    RuntimeEffects& runtime, const value::String& name,
    base::SourceLocation at);
void DumpVarsLevels(
    RuntimeEffects& runtime, std::int64_t levels, base::SourceLocation at);
void DumpVarsOf(
    RuntimeEffects& runtime, std::int64_t levels, Scope* instance,
    base::SourceLocation at);
void DumpVarsOfVariable(
    RuntimeEffects& runtime, const Trigger& variable, base::SourceLocation at);
void DumpOff(RuntimeEffects& runtime);
void DumpOn(RuntimeEffects& runtime);
void DumpAll(RuntimeEffects& runtime);
void DumpLimit(RuntimeEffects& runtime, std::int64_t bytes);
void DumpFlush(RuntimeEffects& runtime);
void DumpPortsOf(
    RuntimeEffects& runtime, Scope* instance, const value::String& name,
    base::SourceLocation at);
void DumpPortsOff(RuntimeEffects& runtime, const value::String& name);
void DumpPortsOn(RuntimeEffects& runtime, const value::String& name);
void DumpPortsAll(RuntimeEffects& runtime, const value::String& name);
void DumpPortsLimit(
    RuntimeEffects& runtime, std::int64_t bytes, const value::String& name);
void DumpPortsFlush(RuntimeEffects& runtime, const value::String& name);

// The run is ending without reaching its end: every dump file of the run, where
// one has begun, is to hold each time step it recorded and be ended at `at`,
// where the design's thread let go of its output. The writers are asked first,
// and work while the ending does what else it has to; the wait returns once
// each file is ended, or is named on the error stream as one its writer can no
// longer end. Nothing here is beyond what a signal handler may call.
void BeginFinishingDumps(SimTime at) noexcept;
void AwaitFinishedDumps() noexcept;

}  // namespace lyra::runtime
