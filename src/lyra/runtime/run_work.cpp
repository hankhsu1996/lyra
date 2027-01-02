#include "lyra/runtime/run_work.hpp"

#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <iterator>
#include <map>
#include <optional>
#include <ostream>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/demanded_waits.hpp"
#include "lyra/runtime/hierarchy_levels.hpp"
#include "lyra/runtime/joined_reactions.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/run_options.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/scope_holder.hpp"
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
auto BusyNanoseconds(const Usage& usage) -> std::int64_t {
  return std::chrono::duration_cast<std::chrono::nanoseconds>(usage.busy)
      .count();
}

auto UsageText(const Usage& usage) -> std::string {
  return std::format(
      R"("busy_ns": {}, "bytes_allocated": {})", BusyNanoseconds(usage),
      usage.bytes_allocated);
}

// The members of a JSON array, written one to a line as each is made.
class JsonArrayWriter {
 public:
  explicit JsonArrayWriter(std::ostream& out) : out_(&out) {
    *out_ << "[";
  }
  void Write(std::string_view row) {
    *out_ << separator_ << "\n" << row;
    separator_ = ",";
  }
  void End() {
    *out_ << "\n  ]";
  }

 private:
  std::ostream* out_;
  std::string_view separator_;
};

// Values kept once each however often they are met, numbered in the order they
// were first met, as a string table numbers its strings.
template <class Value>
class NumberedOnce {
 public:
  auto PositionOf(Value value) -> std::size_t {
    const auto [at, is_new] =
        numbers_.try_emplace(std::move(value), numbers_.size());
    if (is_new) {
      in_order_.push_back(&at->first);
    }
    return at->second;
  }
  [[nodiscard]] auto InOrder() const -> std::span<const Value* const> {
    return in_order_;
  }

 private:
  std::map<Value, std::size_t> numbers_;
  std::vector<const Value*> in_order_;
};

// A piece of the source a procedure is written as: what, and where. Two
// specializations of one module state it apart, and it is one text.
struct WrittenText {
  std::string_view file;
  std::uint32_t line = 0;
  std::uint32_t column = 0;
  std::string_view construct;
  std::string_view name;
  bool for_assertions = false;

  auto operator<=>(const WrittenText&) const = default;
};

// What a procedure waits on, as a reader of its text knows it. What lies in the
// instance the text belongs to is named from the nearest scope around the
// procedure that holds it, as many scopes out as `scopes_out` says, so that it
// is the same in every instance; any other is named in full.
struct NamedWait {
  struct Input {
    std::string name;
    std::optional<std::size_t> scopes_out;
    bool part = false;

    auto operator<=>(const Input&) const = default;
  };

  std::vector<Input> inputs;
  std::optional<support::WaitsOnEveryInput> waits_on_every_input;

  auto operator<=>(const NamedWait&) const = default;
};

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

// `counts` as a JSON array.
template <class Counts>
auto CountsText(const Counts& counts) -> std::string {
  std::string text = "[";
  for (const std::uint64_t count : counts) {
    text += std::format("{}{}", text.size() > 1 ? "," : "", count);
  }
  return text + "]";
}

auto WrittenTextOf(const ProcedureWork& work) -> WrittenText {
  const abi::ProcedureDescription* const described = work.procedure.description;
  if (described == nullptr) {
    throw InternalError(
        "WrittenTextOf: every procedure the source writes is described");
  }
  const base::SourceLocation at = work.procedure.written_at;
  return WrittenText{
      .file = at.IsValid() ? at.File() : std::string_view{},
      .line = at.IsValid() ? at.Line() : 0,
      .column = at.IsValid() ? at.Column() : 0,
      .construct = described->construct,
      .name = described->name,
      .for_assertions = described->for_assertions};
}

// What the name of anything in `scope` begins with, and in each scope around
// it, out to the instance it is part of: its generate blocks are written in
// that instance's text, and what is further out is another's.
auto PrefixesWithinTheInstance(const Scope* scope) -> std::vector<std::string> {
  std::vector<std::string> prefixes;
  for (; scope != nullptr; scope = scope->Parent()) {
    prefixes.push_back(ScopeName(scope) + ".");
    if (CountsAsLevel(*scope)) {
      break;
    }
  }
  return prefixes;
}

// Each place is named as the design declares it, and by nothing where nothing
// declares it.
auto WaitOf(const ProcedureWork& work, const DeclaredPlaces& declared)
    -> NamedWait {
  NamedWait wait{
      .inputs = {}, .waits_on_every_input = work.waits_on_every_input};
  const std::vector<std::string> prefixes =
      PrefixesWithinTheInstance(work.procedure.scope);
  for (const InputWork& input : work.inputs) {
    std::string name = declared.FullNameOf(input.place.Word());
    const auto holding = std::ranges::find_if(
        prefixes,
        [&](const std::string& prefix) { return name.starts_with(prefix); });
    std::optional<std::size_t> scopes_out;
    if (holding != prefixes.end()) {
      scopes_out =
          static_cast<std::size_t>(std::distance(prefixes.begin(), holding));
      name.erase(0, holding->size());
    }
    wait.inputs.push_back(
        {.name = std::move(name),
         .scopes_out = scopes_out,
         // A port may have come to stand for a part of what it is connected to.
         .part = input.on_a_part || !input.place.Path().IsWhole()});
  }
  return wait;
}

void WriteText(JsonArrayWriter& rows, const WrittenText& text) {
  rows.Write(
      std::format(
          R"({{"construct": {}, "name": {}, "file": {}, "line": {}, )"
          R"("column": {}, "for_assertions": {}}})",
          JsonString(text.construct), JsonString(text.name),
          JsonString(text.file), text.line, text.column, text.for_assertions));
}

void WriteWait(JsonArrayWriter& rows, const NamedWait& wait) {
  std::string inputs;
  for (const NamedWait::Input& input : wait.inputs) {
    inputs += std::format(
        R"({}{{"name": {}, "scopes_out": {}, "part": {}}})",
        inputs.empty() ? "" : ", ", JsonString(input.name),
        input.scopes_out.has_value() ? std::to_string(*input.scopes_out)
                                     : "null",
        input.part);
  }
  rows.Write(
      std::format(
          R"({{"inputs": [{}]{}}})", inputs,
          wait.waits_on_every_input.has_value()
              ? std::format(
                    R"(, "waits_on_every_input": {})",
                    JsonString(support::TextOf(*wait.waits_on_every_input)))
              : ""));
}

// The places the procedures wait on, as the design declares them.
auto DeclaredInputs(const KeptWork& kept, RuntimeEffects& run)
    -> DeclaredPlaces {
  std::unordered_set<const void*> words;
  for (const ProcedureWork& work : kept.procedures) {
    for (const InputWork& input : work.inputs) {
      words.insert(input.place.Word());
    }
  }
  return {run, words};
}

// Writes what each procedure did, a procedure by where its scope stands in
// `scopes`, and then the texts and the waits its rows name by position. The
// first record is the run's own share.
void WriteProcedures(
    std::ostream& out, const KeptWork& kept, RuntimeEffects& run,
    const std::unordered_map<const Scope*, std::size_t>& scopes) {
  const DeclaredPlaces declared = DeclaredInputs(kept, run);
  NumberedOnce<WrittenText> texts;
  NumberedOnce<NamedWait> waits;
  out << "  \"waited_again_because\": [";
  std::string_view separator;
  for (std::size_t why = 0; why < kWaitsAgainCount; ++why) {
    out << separator << JsonString(TextOf(static_cast<WaitsAgainBecause>(why)));
    separator = ", ";
  }
  out << "],\n  \"procedures\": {\"columns\": [\"scope\", \"text\", \"wait\", "
         "\"runs\", \"told_nothing\", \"woken\", "
         "\"reached_while_not_waiting\", \"asked\", \"stopped_waiting\", "
         "\"busy_ns\", \"bytes_allocated\", \"woken_through\", "
         "\"waited_again\"], \"rows\": ";
  JsonArrayWriter rows(out);
  for (const ProcedureWork& work : kept.procedures | std::views::drop(1)) {
    const Scope* const scope = work.procedure.scope;
    const bool ever_again =
        std::ranges::any_of(work.waited_again, std::identity{});
    rows.Write(
        std::format(
            "[{},{},{},{},{},{},{},{},{},{},{},{},{}]",
            scope != nullptr ? std::to_string(scopes.at(scope)) : "null",
            texts.PositionOf(WrittenTextOf(work)),
            waits.PositionOf(WaitOf(work, declared)), work.runs,
            work.told_nothing, work.woken, work.reached_while_not_waiting,
            work.asked, work.stopped_waiting, BusyNanoseconds(work.usage),
            work.usage.bytes_allocated,
            CountsText(work.inputs | std::views::transform(&InputWork::woken)),
            ever_again ? CountsText(work.waited_again) : "[]"));
  }
  rows.End();
  out << "},\n  \"texts\": ";
  JsonArrayWriter text_rows(out);
  for (const WrittenText* const text : texts.InOrder()) {
    WriteText(text_rows, *text);
  }
  text_rows.End();
  out << ",\n  \"waits\": ";
  JsonArrayWriter wait_rows(out);
  for (const NamedWait* const wait : waits.InOrder()) {
    WriteWait(wait_rows, *wait);
  }
  wait_rows.End();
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
void WriteRandomizeCalls(std::ostream& out, const KeptWork& kept) {
  JsonArrayWriter rows(out);
  for (const auto& [place, work] : kept.randomize_calls) {
    rows.Write(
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
  rows.End();
}

// Writes each scope of the design by its path, a scope before those it holds,
// so a run writes them in one order however they were laid out in memory.
// Answers where in the table each stands.
auto WriteScopes(std::ostream& out, const KeptWork& kept, RuntimeEffects& run)
    -> std::unordered_map<const Scope*, std::size_t> {
  std::unordered_map<const Scope*, std::size_t> positions;
  out << R"({"columns": ["scope", "busy_ns", "bytes_allocated"], "rows": )";
  JsonArrayWriter rows(out);
  const auto write = [&](const Scope* scope) {
    positions.emplace(scope, positions.size());
    const Usage& usage = kept.scopes.at(scope);
    rows.Write(
        std::format(
            "[{},{},{}]", JsonString(ScopeName(scope)), BusyNanoseconds(usage),
            usage.bytes_allocated));
  };
  write(DesignRoot(run));
  auto write_below = [&](const ScopeHolder& holder) {
    if (const auto* const scope = std::get_if<Scope*>(&holder)) {
      write(*scope);
    }
  };
  ForEachScopeHolder(
      AsRuntime(run), base::FunctionRef<void(const ScopeHolder&)>(write_below));
  rows.End();
  out << "}";
  return positions;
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
}

void KeptWork::PassBegins(support::Region region, support::Region executed) {
  ++WorkOf(region).passes;
  if (executing != executed || region != executed) {
    executing = executed;
    ++execution;
  }
}

auto KeptWork::RunsAgain(const Schedulable& scheduled) -> bool {
  return std::exchange(last_ran_in[&scheduled], execution) == execution;
}

auto KeptWork::WorkOf(support::Region region) -> RegionWork& {
  return counts.regions.at(static_cast<std::size_t>(region));
}

void KeptWork::Keep(const ProcedureContext& procedure) {
  if (procedure.id.value < procedures.size()) {
    return;
  }
  if (procedure.id.value > procedures.size()) {
    throw InternalError(
        "KeptWork::Keep: the run numbers its procedures as it makes them, and "
        "one was numbered and never kept -- please report this as a bug");
  }
  procedures.emplace_back().procedure = procedure;
}

auto KeptWork::WorkOf(ProcedureId procedure) -> ProcedureWork& {
  return procedures.at(procedure.value);
}

auto KeptWork::WorkOf(ProcedureRef procedure) -> ProcedureWork& {
  return WorkOf(NumberOf(procedure));
}

auto KeptWork::WorksOf(const Schedulable& scheduled)
    -> std::ranges::subrange<Procedures::iterator> {
  const ProcedureRef procedure = scheduled.Procedure();
  const auto named = procedure.Get();
  const auto* const reaction = std::get_if<const Reaction*>(&named);
  const auto first = procedures.begin() +
                     static_cast<std::ptrdiff_t>(NumberOf(procedure).value);
  const std::size_t count =
      reaction != nullptr ? (*reaction)->ProcedureCount() : 1;
  return {first, first + static_cast<std::ptrdiff_t>(count)};
}

void KeptWork::CountWoken(const Schedulable& scheduled) {
  for (ProcedureWork& work : WorksOf(scheduled)) {
    ++work.woken;
  }
}

auto KeptWork::WorkOfRun(ProcedureId procedure) -> ProcedureWork* {
  return &WorkOf(procedure);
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
  return WorkOfRun(scheduled.Procedure());
}

void CountWaitingOnEvery(
    ProcedureRef procedure, support::WaitsOnEveryInput why) {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().WorkOf(procedure).waits_on_every_input = why;
  }
}

auto KeptWork::UsageOf(ProcedureId procedure) -> Usage& {
  return WorkOf(procedure).usage;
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
  return UsageOf(scheduled.Procedure());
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
void WriteRunStatistics(
    std::ostream& out, const KeptWork& kept, RuntimeEffects& run) {
  // Read before anything is written, which takes time and blocks of its own.
  const HeldBytes held = kept.held;
  const Usage own = kept.procedures.front().usage;
  std::string members;
  for (const Count& one : CountsOf(kept.counts)) {
    members += std::format(
        "{}    \"{}\": {}", members.empty() ? "" : ",\n", one.kind, one.count);
  }
  out << std::format(
      "{{\n  \"work\": {{\n{}\n  }},\n  \"run\": {{{}}},\n"
      "  \"held\": {{\"bytes after ranking\": {}, \"most bytes while "
      "ranking\": "
      "{}, \"most bytes while not ranking\": {}}},\n  \"scopes\": ",
      members, UsageText(own), held.after_ranking, held.most_while_ranking,
      held.most_while_not_ranking);
  const std::unordered_map<const Scope*, std::size_t> scopes =
      WriteScopes(out, kept, run);
  out << ",\n";
  WriteProcedures(out, kept, run, scopes);
  out << ",\n  \"randomize_calls\": ";
  WriteRandomizeCalls(out, kept);
  out << "\n}\n";
}

}  // namespace lyra::runtime
