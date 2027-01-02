#include "lyra/runtime/run_work.hpp"

#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/demanded_waits.hpp"
#include "lyra/runtime/joined_reactions.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_options.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/vpi_variable.hpp"
#include "lyra/support/region.hpp"
#include "lyra/support/scope_kind.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::runtime {

namespace {

// LRM 4.4's name for each region.
auto RegionName(support::Region region) -> std::string_view {
  switch (region) {
    case support::Region::kPreponed:
      return "Preponed";
    case support::Region::kPreActive:
      return "Pre-Active";
    case support::Region::kActive:
      return "Active";
    case support::Region::kInactive:
      return "Inactive";
    case support::Region::kPreNba:
      return "Pre-NBA";
    case support::Region::kNba:
      return "NBA";
    case support::Region::kPostNba:
      return "Post-NBA";
    case support::Region::kObserved:
      return "Observed";
    case support::Region::kReactive:
      return "Reactive";
    case support::Region::kReInactive:
      return "Re-Inactive";
    case support::Region::kReNba:
      return "Re-NBA";
    case support::Region::kPrePostponed:
      return "Pre-Postponed";
    case support::Region::kPostponed:
      return "Postponed";
  }
  throw InternalError("RegionName: unknown region");
}

auto TextOf(RunsApartBecause why) -> std::string_view {
  switch (why) {
    case RunsApartBecause::kAnotherDrivesTheirNet:
      return "another drives their net";
    case RunsApartBecause::kTheyWriteWhatTheyWaitFor:
      return "they write what they wait for";
    case RunsApartBecause::kAStatementMayTakeItOver:
      return "a statement may take over what they write";
    case RunsApartBecause::kForeignCodeDecides:
      return "foreign code decides what they write";
    case RunsApartBecause::kSomethingRunsAtTheChange:
      return "something runs at a change they make";
  }
  throw InternalError("TextOf: unknown RunsApartBecause");
}

struct Count {
  std::string kind;
  std::uint64_t count = 0;
};

auto CountsOf(const RunWork& work) -> std::vector<Count> {
  std::vector<Count> counts{{.kind = "time slots", .count = work.time_slots}};
  for (std::size_t index = 0; index < work.regions.size(); ++index) {
    const std::string_view region =
        RegionName(static_cast<support::Region>(index));
    const RegionWork& done = work.regions.at(index);
    counts.push_back(
        {.kind = std::format("{} passes", region), .count = done.passes});
    counts.push_back(
        {.kind = std::format("{} executions run", region),
         .count = done.executions_run});
    counts.push_back(
        {.kind = std::format("{} executions run again", region),
         .count = done.executions_run_again});
    counts.push_back(
        {.kind = std::format("{} executions run by rank", region),
         .count = done.executions_run_by_rank});
    counts.push_back(
        {.kind = std::format("{} deferred effects run", region),
         .count = done.deferred_effects_run});
    counts.push_back(
        {.kind = std::format("{} timers fired", region),
         .count = done.timers_fired});
  }
  counts.push_back(
      {.kind = "executions run at the occurrence",
       .count = work.executions_run_at_the_occurrence});
  counts.push_back({.kind = "changes told", .count = work.changes_told});
  counts.push_back(
      {.kind = "memberships reached", .count = work.memberships_reached});
  counts.push_back(
      {.kind = "memberships reached while not waiting",
       .count = work.memberships_reached_while_not_waiting});
  counts.push_back(
      {.kind = "executions woken", .count = work.executions_woken});
  counts.push_back(
      {.kind = "clocked processes run", .count = work.clocked_processes_run});
  counts.push_back(
      {.kind = "reactions ranked", .count = work.reactions_ranked});
  counts.push_back({.kind = "ranking visits", .count = work.ranking_visits});
  counts.push_back(
      {.kind = "net names folded", .count = work.net_names_folded});
  counts.push_back(
      {.kind = "net names written", .count = work.net_names_written});
  counts.push_back(
      {.kind = "connected values written",
       .count = work.connected_values_written});
  counts.push_back({.kind = "procedures kept", .count = work.procedures_kept});
  counts.push_back(
      {.kind = "reactions running several processes",
       .count = work.reactions_running_several});
  for (std::size_t why = 0; why < work.reactions_taken_apart.size(); ++why) {
    counts.push_back(
        {.kind = std::format(
             "joined processes run apart, {}",
             TextOf(static_cast<RunsApartBecause>(why))),
         .count = work.reactions_taken_apart.at(why)});
  }
  return counts;
}

// `text` as a JSON string (RFC 8259 section 7): a scope's path holds whatever
// an escaped identifier may, and a file's name whatever the host allows.
auto JsonString(std::string_view text) -> std::string {
  std::string quoted = "\"";
  for (const char c : text) {
    if (c == '"' || c == '\\') {
      quoted += '\\';
      quoted += c;
    } else if (static_cast<unsigned char>(c) < 0x20) {
      quoted += std::format(R"(\u{:04x})", static_cast<unsigned char>(c));
    } else {
      quoted += c;
    }
  }
  quoted += '"';
  return quoted;
}

// A scope as a report names it: its hierarchical path, the implicit root's own
// name for the top of the tree (LRM 23.3.1), and nothing for no scope -- a
// namespace's initializer runs in none.
auto ScopeName(const Scope* scope) -> std::string {
  if (scope == nullptr) {
    return "";
  }
  if (scope->Parent() == nullptr) {
    return support::kDesignRootName;
  }
  return std::string{scope->HierarchicalPath().View()};
}

// In nanoseconds, since one execution often takes less than a microsecond.
auto UsageText(const Usage& usage) -> std::string {
  return std::format(
      R"("busy_ns": {}, "bytes_allocated": {})",
      std::chrono::duration_cast<std::chrono::nanoseconds>(usage.busy).count(),
      usage.bytes_allocated);
}

// `rows` as the members of a JSON array, one to a line.
auto ArrayText(std::span<const std::string> rows) -> std::string {
  std::string text = "[";
  std::string_view separator;
  for (const std::string& row : rows) {
    text += std::format("{}\n    {}", separator, row);
    separator = ",";
  }
  return text + "\n  ]";
}

auto TextOf(WaitsAgainBecause why) -> std::string_view {
  switch (why) {
    case WaitsAgainBecause::kItChangedSomething:
      return "a run of it made a change";
    case WaitsAgainBecause::kAnotherWroteItsOutput:
      return "another process wrote what it gives";
    case WaitsAgainBecause::kItsResultRestsOnEvery:
      return "its result came to rest on every input";
    case WaitsAgainBecause::kBeingAwayDidNotPay:
      return "the inputs it still waited on ran it for nothing too often";
    case WaitsAgainBecause::kEveryWaitWasRead:
      return "the run looked over what every process waits on";
    case WaitsAgainBecause::kItsProcessesRunApart:
      return "the processes it ran as one with began to run apart";
  }
  throw InternalError("TextOf: unknown WaitsAgainBecause");
}

// What a procedure waits on, each place by the name the design declares it
// under, and by none where it declares it under none.
auto InputsText(
    const ProcedureWork& work,
    const std::unordered_map<const void*, std::string>& names) -> std::string {
  std::string text;
  for (const InputWork& input : work.inputs) {
    const auto named = names.find(input.place.Word());
    // A port may have come to stand for a part of what it is connected to.
    const bool on_a_part = input.on_a_part || !input.place.Path().IsWhole();
    text += std::format(
        R"({}{{"name": {}, "part": {}, "woken": {}}})",
        text.empty() ? "" : ", ",
        JsonString(named != names.end() ? named->second : ""), on_a_part,
        input.woken);
  }
  return text;
}

// What ended each time a procedure was away from some input.
auto WaitedAgainText(const ProcedureWork& work) -> std::string {
  std::string text;
  for (std::size_t why = 0; why < work.waited_again.size(); ++why) {
    if (const std::uint64_t times = work.waited_again.at(why); times != 0) {
      text += std::format(
          "{}\"{}\": {}", text.empty() ? "" : ", ",
          TextOf(static_cast<WaitsAgainBecause>(why)), times);
    }
  }
  return text;
}

// Each procedure by the instance it belongs to, what the source writes it as,
// and where.
auto ProceduresText(const KeptWork& kept, RuntimeEffects& run) -> std::string {
  const std::unordered_map<const void*, std::string> names =
      FullNamesByPlace(run);
  std::vector<std::string> rows;
  // The first is the run's own share, and a number no procedure was charged
  // under holds none.
  for (const ProcedureWork& work : kept.procedures) {
    if (work.procedure.id == kNoProcedure.id) {
      continue;
    }
    const abi::ProcedureDescription* const described =
        work.procedure.description;
    if (described == nullptr) {
      throw InternalError(
          "ProceduresText: every procedure the source writes is described");
    }
    const base::SourceLocation at = work.procedure.written_at;
    rows.push_back(
        std::format(
            "{{\"scope\": {}, \"construct\": {}, \"name\": {}, \"file\": {}, "
            "\"line\": {}, \"column\": {}, \"runs\": {}, \"told_nothing\": {}, "
            "\"woken\": {}, \"reached_while_not_waiting\": {}, "
            "\"inputs\": [{}], \"asked\": {}, "
            "\"stopped_waiting\": {}, \"waited_again\": {{{}}}, {}{}}}",
            JsonString(ScopeName(work.procedure.scope)),
            JsonString(described->construct), JsonString(described->name),
            JsonString(at.IsValid() ? at.File() : ""),
            at.IsValid() ? at.Line() : 0, at.IsValid() ? at.Column() : 0,
            work.runs, work.told_nothing, work.woken,
            work.reached_while_not_waiting, InputsText(work, names), work.asked,
            work.stopped_waiting, WaitedAgainText(work),
            work.waits_on_every_input.has_value()
                ? std::format(
                      R"("waits_on_every_input": {}, )",
                      JsonString(support::TextOf(*work.waits_on_every_input)))
                : "",
            UsageText(work.usage)));
  }
  return ArrayText(rows);
}

// The kinds of draw one `randomize()` made, on the line of its row.
auto DrawnText(const RandomizeCallWork& work) -> std::string {
  std::string text = "[";
  std::string_view separator;
  for (const auto& [kind, drawn] : work.drawn) {
    std::string widths;
    for (const auto& [width, values] : kind.widths) {
      widths += std::format(
          "{}\"{}\": {}", widths.empty() ? "" : ", ", width, values);
    }
    std::string operations;
    for (const auto& [operation, times] : kind.operations) {
      operations += std::format(
          "{}\"{}{}\": {}", operations.empty() ? "" : ", ", operation.name,
          operation.of_constant ? " with a constant" : "", times);
    }
    text += std::format(
        "{}{{\"widths\": {{{}}}, \"operations\": {{{}}}, \"draws\": {}, "
        "\"uneven\": {}, \"most_finding\": {}, \"drawing\": {}}}",
        separator, widths, operations, drawn.draws, drawn.uneven,
        drawn.most_finding, drawn.drawing);
    separator = ", ";
  }
  return text + "]";
}

// Each `randomize()` by where the source writes it, in the order of the text.
auto RandomizeCallsText(const KeptWork& kept) -> std::string {
  std::vector<std::string> rows;
  for (const auto& [place, work] : kept.randomize_calls) {
    rows.push_back(
        std::format(
            "{{\"file\": {}, \"line\": {}, \"column\": {}, \"calls\": {}, "
            "\"failed\": {}, \"statements\": {}, \"most_bits_open\": {}, "
            "\"diagrams_built\": {}, \"sat_solvers_built\": {}, "
            "\"sat_questions\": {}, \"finding\": {}, \"drawn\": {}, {}}}",
            JsonString(place.file), place.line, place.column, work.calls,
            work.failed, work.statements, work.most_bits_open,
            work.diagrams_built, work.sat_solvers_built, work.sat_questions,
            work.finding, DrawnText(work), UsageText(work.usage)));
  }
  return ArrayText(rows);
}

// Each scope by its path, so a run writes them in one order however its
// scopes were laid out in memory.
auto ScopesText(const KeptWork& kept) -> std::string {
  std::vector<std::pair<std::string, const Usage*>> named;
  for (const auto& [scope, usage] : kept.scopes) {
    named.emplace_back(ScopeName(scope), &usage);
  }
  std::ranges::sort(named, {}, &std::pair<std::string, const Usage*>::first);
  std::vector<std::string> rows;
  for (const auto& [name, usage] : named) {
    rows.push_back(
        std::format(
            "{{\"scope\": {}, {}}}", JsonString(name), UsageText(*usage)));
  }
  return ArrayText(rows);
}

}  // namespace

constinit thread_local Usage* Charging::charged_ = nullptr;
constinit thread_local HeldBytes* Charging::held_ = nullptr;
constinit thread_local std::chrono::steady_clock::time_point Charging::since_{};

void Charging::Begin(Usage& run, HeldBytes& held) {
  charged_ = &run;
  held_ = &held;
  since_ = std::chrono::steady_clock::now();
}

auto Charging::SwitchTo(Usage& next) -> Usage& {
  const std::chrono::steady_clock::time_point now =
      std::chrono::steady_clock::now();
  Usage& outer = *charged_;
  outer.busy += now - since_;
  charged_ = &next;
  since_ = now;
  return outer;
}

void Charging::Allocated(std::size_t size, std::size_t block) {
  if (charged_ != nullptr) {
    charged_->bytes_allocated += size;
  }
  if (held_ == nullptr) {
    return;
  }
  HeldBytes& held = *held_;
  held.now += static_cast<std::int64_t>(block);
  std::int64_t& most =
      held.ranking ? held.most_while_ranking : held.most_while_not_ranking;
  most = std::max(most, held.now);
}

void Charging::Released(std::size_t block) {
  if (held_ != nullptr) {
    held_->now -= static_cast<std::int64_t>(block);
  }
}

void KeptWork::SlotBegins() {
  ++counts.time_slots;
  executing.reset();
  ran_in_execution.clear();
}

void KeptWork::PassBegins(support::Region region, support::Region executed) {
  ++WorkOf(region).passes;
  if (executing != executed || region != executed) {
    executing = executed;
    ran_in_execution.clear();
  }
}

auto KeptWork::RunsAgain(const Schedulable& scheduled) -> bool {
  return !ran_in_execution.insert(&scheduled).second;
}

auto KeptWork::WorkOf(support::Region region) -> RegionWork& {
  return counts.regions.at(static_cast<std::size_t>(region));
}

// The run numbers its procedures densely as it makes them, so the table grows
// to the highest number charged.
auto KeptWork::WorkOf(ProcedureRef procedure) -> ProcedureWork& {
  const ProcedureContext named = ProcedureOf(procedure);
  const std::size_t at = named.id.value;
  if (at >= procedures.size()) {
    procedures.resize(at + 1);
  }
  ProcedureWork& work = procedures[at];
  if (work.procedure.id != named.id) {
    work.procedure = named;
  }
  return work;
}

void KeptWork::ForEachWorkOf(
    const Schedulable& scheduled,
    base::FunctionRef<void(ProcedureWork&)> count) {
  const ProcedureRef procedure = scheduled.Context().procedure;
  const auto named = procedure.Get();
  if (const auto* const reaction = std::get_if<const Reaction*>(&named)) {
    auto count_each = [&](const ProcedureContext& each) {
      count(WorkOf(ProcedureRef(each)));
    };
    (*reaction)->ForEachProcedure(
        base::FunctionRef<void(const ProcedureContext&)>(count_each));
    return;
  }
  count(WorkOf(procedure));
}

void KeptWork::CountWoken(const Schedulable& scheduled) {
  auto count = [](ProcedureWork& work) { ++work.woken; };
  ForEachWorkOf(scheduled, base::FunctionRef<void(ProcedureWork&)>(count));
}

void KeptWork::WaitBuilt(const WatchingAwaiter& wait, ProcedureRef procedure) {
  waits_built.insert_or_assign(&wait, &WorkOf(procedure));
}

void KeptWork::CountReachedWhileNotWaiting(const WatchingAwaiter& wait) {
  ++counts.memberships_reached_while_not_waiting;
  ++waits_built.at(&wait)->reached_while_not_waiting;
}

auto KeptWork::WorkOfRun(ProcedureRef procedure) -> ProcedureWork* {
  const auto named = procedure.Get();
  if (const auto* const reaction = std::get_if<const Reaction*>(&named);
      reaction != nullptr && (*reaction)->RunsSeveralAsOne()) {
    return nullptr;
  }
  return &WorkOf(procedure);
}

auto KeptWork::WorkOfRun(const Schedulable& scheduled) -> ProcedureWork* {
  return WorkOfRun(scheduled.Context().procedure);
}

void CountWaitingOnEvery(
    ProcedureRef procedure, support::WaitsOnEveryInput why) {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().WorkOf(procedure).waits_on_every_input = why;
  }
}

auto KeptWork::UsageOf(ProcedureRef procedure) -> Usage& {
  return std::visit(
      Overloaded{
          [&](const Reaction*) -> Usage& { return WorkOf(procedure).usage; },
          [&](const ProcedureContext*) -> Usage& {
            return WorkOf(procedure).usage;
          },
          [&](Scope* initialized) -> Usage& { return UsageOf(*initialized); }},
      procedure.Get());
}

auto KeptWork::UsageOf(const Scope& scope) -> Usage& {
  return scopes[&scope];
}

auto KeptWork::UsageOf(const Schedulable& scheduled) -> Usage& {
  return UsageOf(scheduled.Context().procedure);
}

void KeptWork::BuildingBegins(const Scope& scope) {
  Usage& outer = Charging::SwitchTo(UsageOf(scope));
  being_built.emplace_back(&scope, &outer);
}

// A scope's construction ends as it is handed over, to its parent or, for the
// root, to the run, and scopes are built one inside another; one handed over
// out of that order is a defect of the code that built it.
void KeptWork::BuildingEnds(const Scope& scope) {
  if (being_built.empty() || being_built.back().first != &scope) {
    throw InternalError(
        "KeptWork::BuildingEnds: a scope was handed over that is not the one "
        "being built -- please report this as a bug");
  }
  Charging::SwitchTo(*being_built.back().second);
  being_built.pop_back();
}

// What a ranking holds as it begins is held while it runs, though it takes
// nothing.
void KeptWork::RankingBegins() {
  held.ranking = true;
  held.most_while_ranking = std::max(held.most_while_ranking, held.now);
}

void KeptWork::RankingEnds() {
  held.ranking = false;
  held.after_ranking = held.now;
}

auto KeptWork::WorkOf(base::SourceLocation at) -> RandomizeCallWork& {
  const Place place =
      at.IsValid()
          ? Place{.file = at.File(), .line = at.Line(), .column = at.Column()}
          : Place{};
  return randomize_calls[place];
}

auto KeptWork::Randomizing() const -> RandomizeCallWork& {
  if (randomizing == nullptr) {
    throw InternalError(
        "KeptWork::Randomizing: a constraint is solved within no call of "
        "'randomize' -- please report this as a bug");
  }
  return *randomizing;
}

RandomizeCallUnderWay::RandomizeCallUnderWay(base::SourceLocation at) {
  if constexpr (kKeepsStatistics) {
    KeptWork& kept = TheKeptWork();
    work_ = &kept.WorkOf(at);
    ++work_->calls;
    around_ = std::exchange(kept.randomizing, work_);
    outer_ = &Charging::SwitchTo(work_->usage);
  }
}

RandomizeCallUnderWay::~RandomizeCallUnderWay() {
  if constexpr (kKeepsStatistics) {
    work_->most_bits_open += most_open_;
    TheKeptWork().randomizing = around_;
    Charging::SwitchTo(*outer_);
  }
}

void RandomizeCallUnderWay::Stated(std::uint64_t open) {
  if constexpr (kKeepsStatistics) {
    ++work_->statements;
    most_open_ = std::max(most_open_, open);
  }
}

void RandomizeCallUnderWay::Failed() {
  if constexpr (kKeepsStatistics) {
    ++work_->failed;
  }
}

auto TheKeptWork() -> KeptWork& {
  static KeptWork& kept = *new KeptWork();
  return kept;
}

auto RunStatisticsFile(std::span<const std::string> plusargs)
    -> std::optional<std::string> {
  std::optional<std::string> file;
  for (const std::string& argument : plusargs) {
    if (const auto given = GivenTo(argument, RunOption::kStatistics)) {
      file = std::string(*given);
    }
  }
  return file;
}

// Every kind of work is named by this file in plain text, so none needs
// escaping.
auto RunStatisticsText(const KeptWork& kept, RuntimeEffects& run)
    -> std::string {
  // Read before the text is made, which takes time and blocks of its own.
  const HeldBytes held = kept.held;
  const Usage own = kept.procedures.front().usage;
  std::string members;
  for (const Count& one : CountsOf(kept.counts)) {
    members += std::format(
        "{}    \"{}\": {}", members.empty() ? "" : ",\n", one.kind, one.count);
  }
  return std::format(
      "{{\n  \"work\": {{\n{}\n  }},\n  \"run\": {{{}}},\n"
      "  \"held\": {{\"bytes after ranking\": {}, \"most bytes while "
      "ranking\": "
      "{}, \"most bytes while not ranking\": {}}},\n"
      "  \"procedures\": {},\n  \"randomize_calls\": {},\n"
      "  \"scopes\": {}\n}}\n",
      members, UsageText(own), held.after_ranking, held.most_while_ranking,
      held.most_while_not_ranking, ProceduresText(kept, run),
      RandomizeCallsText(kept), ScopesText(kept));
}

}  // namespace lyra::runtime
