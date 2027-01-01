#include "lyra/runtime/access_report.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <string_view>
#include <tuple>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/run_time_class.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/part_step.hpp"
#include "lyra/support/read_set.hpp"
#include "lyra/value/constant_span.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

// An order on what a reached place is watched for -- the place, the part of
// it, the positions of that part -- so that one reached many times, by every
// call of a function a loop makes, is watched once. Every place an evaluation
// reaches is watched only for being reached, so nothing else tells two apart.
auto LeafKey(const Trigger& trigger) {
  const std::optional<PositionRun>& run = trigger.part.run;
  return std::tuple{
      trigger.observable,
      trigger.through,
      trigger.part.path.IsInexact(),
      run.has_value(),
      run.has_value() ? run->first : 0,
      run.has_value() ? run->count : 0};
}

auto LeafBefore(const Trigger& a, const Trigger& b) -> bool {
  if (LeafKey(a) != LeafKey(b)) return LeafKey(a) < LeafKey(b);
  return std::ranges::lexicographical_compare(
      a.part.path.Steps(), b.part.path.Steps());
}

auto SameLeaf(const Trigger& a, const Trigger& b) -> bool {
  return LeafKey(a) == LeafKey(b) && a.part.path == b.part.path;
}

}  // namespace

AccessReport::AccessReport(Purpose purpose) : purpose_(purpose) {
}

auto AccessReport::ForWaitedEvaluation() -> AccessReport {
  return AccessReport{Purpose::kWaitedEvaluation};
}

auto AccessReport::ImplicitListOf(
    const abi::AccessSummary* summary, const void* on) -> AccessReport {
  AccessReport report{Purpose::kImplicitList};
  report.ReportAccesses(summary, on);
  report.SettleAsImplicitList();
  return report;
}

auto AccessReport::ReadsOf(const abi::AccessSummary* summary, const void* on)
    -> AccessReport {
  AccessReport report{Purpose::kReads};
  report.reached_.reserve(
      summary->reads.Entries().size() +
      summary->compared_reads.Entries().size());
  report.AddReads(*summary, on);
  return report;
}

auto AccessReport::ForConstantEvaluation() -> AccessReport {
  return AccessReport{Purpose::kConstantEvaluation};
}

auto AccessReport::ForWrites() -> AccessReport {
  return AccessReport{Purpose::kWrites};
}

AccessReport::AccessReport(AccessReport&&) noexcept = default;
auto AccessReport::operator=(AccessReport&&) noexcept
    -> AccessReport& = default;
AccessReport::~AccessReport() = default;

// A place is watched only for being reached. The process decides by its own
// evaluation, so nothing is asked where the change happens. An implicit list
// wakes on any change to what it lists, a per-interval observer on the net
// change an interval leaves of it. A process that says which of its reads its
// result rests on calls no function, so what it reads is all that is told, in
// the order it states them.
void AccessReport::Add(
    WatchedPlace place, std::span<const std::int64_t> steps, std::int64_t first,
    std::int64_t count) {
  const auto read = support::ReadSet::Of(reached_.size());
  reached_.emplace_back(place, Observation::OnReaching(), steps, first, count)
      .reads = read;
}

void AccessReport::AddCompared(
    WatchedPlace place, std::span<const std::int64_t> steps, std::int64_t first,
    std::int64_t count, Observation part) {
  reached_.emplace_back(place, std::move(part), steps, first, count);
}

void AccessReport::AddObject(GcObject* object) {
  std::shared_ptr<GcObject> owned = object->weak_from_this().lock();
  if (owned == nullptr) return;
  held_.push_back(std::move(owned));
  reached_.emplace_back(
      WatchedPlace{EventSourceOf(object)}, Observation::OnReaching(),
      std::span<const std::int64_t>{}, 0, support::kWholePartCount);
}

void AccessReport::AddExpiry(
    IntrusiveHList<WaitMembership>& expiry, std::shared_ptr<void> referent) {
  expiries_.push_back(&expiry);
  held_.push_back(std::move(referent));
}

auto AccessReport::PartAt(
    WatchedPlace place, std::span<const std::int64_t> steps, std::int64_t first,
    std::int64_t count) -> VariablePart {
  return VariablePart{
      .path = place.PathOf(steps), .run = RunInPart(first, count)};
}

void AccessReport::Exclude(
    WatchedPlace place, std::span<const std::int64_t> steps, std::int64_t first,
    std::int64_t count) {
  excluded_.push_back(
      PartOfPlace{
          .place = place.ReportedTo(),
          .part = PartAt(place, steps, first, count)});
}

void AccessReport::AddWritten(
    WatchedPlace place, std::span<const std::int64_t> steps, std::int64_t first,
    std::int64_t count) {
  const VariablePart part = PartAt(place, steps, first, count);
  excluded_.push_back(PartOfPlace{.place = place.ReportedTo(), .part = part});
  written_.push_back(PartOfStorage{.storage = place.WrittenTo(), .part = part});
}

void AccessReport::AddWrittenSomewhereInside(
    WatchedPlace place, std::span<const std::int64_t> steps, std::int64_t first,
    std::int64_t count) {
  written_.push_back(
      PartOfStorage{
          .storage = place.WrittenTo(),
          .part = PartAt(place, steps, first, count)});
}

void AccessReport::SettleAsImplicitList() {
  // Positions `[first, end)` of a part: bits of a packed value, elements of
  // an array.
  using Interval = std::pair<std::uint64_t, std::uint64_t>;
  // What the list watches of one part of a place: all of it, or these
  // intervals of its positions. A part is listed once however many reads
  // reached it, since a write there is tested once per leaf.
  struct Watched {
    Observable* place = nullptr;
    const ErasedReference* through = nullptr;
    PartPath path{};
    bool whole = false;
    std::vector<Interval> intervals;
    support::ReadSet reads = support::ReadSet::None();
  };
  std::vector<Watched> watched;
  // A read whose part's value its leaf compares is listed as it was read: what
  // a write tells of it says only that it may have changed, so it is no part a
  // merged leaf could stand for.
  std::vector<Trigger> compared;
  for (const Trigger& read : reached_) {
    const PartPath& read_path = read.part.path;
    const std::optional<PositionRun>& read_run = read.part.run;
    std::vector<Interval> intervals;
    if (read_run.has_value()) {
      intervals.emplace_back(read_run->first, EndOf(*read_run));
    }
    bool taken_whole = false;
    for (const PartOfPlace& entry : excluded_) {
      const PartPath& entry_path = entry.part.path;
      const std::optional<PositionRun>& entry_run = entry.part.run;
      // An inexact path says only that the entry lies somewhere in a part, so
      // it takes out nothing.
      if (entry.place != read.observable || entry_path.IsInexact()) {
        continue;
      }
      const std::size_t read_depth = read_path.Steps().size();
      const std::size_t entry_depth = entry_path.Steps().size();
      // The positions of the read's part the entry covers.
      std::uint64_t first = 0;
      std::uint64_t end = 0;
      if (entry_path.IsPrefixOf(read_path)) {
        // The entry is the read's part or one holding it: all of that part, or
        // the positions it names, which one level up are the element the
        // read's part lies in.
        const bool holds_read =
            entry_depth < read_depth && entry_run.has_value() &&
            std::cmp_less_equal(
                entry_run->first, read_path.Steps()[entry_depth]) &&
            read_path.Steps()[entry_depth] -
                    static_cast<std::uint64_t>(entry_run->first) <
                static_cast<std::uint64_t>(entry_run->count);
        if (!entry_run.has_value() || holds_read) {
          taken_whole = true;
          break;
        }
        if (entry_depth != read_depth) continue;
        first = static_cast<std::uint64_t>(entry_run->first);
        end = static_cast<std::uint64_t>(EndOf(*entry_run));
      } else if (
          !entry_run.has_value() && entry_depth == read_depth + 1 &&
          read_path.IsPrefixOf(entry_path)) {
        // The entry is one element of the array the read names some of.
        first = entry_path.Steps()[read_depth];
        end = first + 1;
      } else {
        continue;
      }
      if (!read_run.has_value()) continue;
      std::vector<Interval> kept;
      for (const auto& [lo, hi] : intervals) {
        if (end <= lo || hi <= first) {
          kept.emplace_back(lo, hi);
          continue;
        }
        if (lo < first) kept.emplace_back(lo, first);
        if (end < hi) kept.emplace_back(end, hi);
      }
      intervals = std::move(kept);
    }
    if (taken_whole) continue;
    if (!read.observation.DecidesNothing()) {
      compared.push_back(read);
      continue;
    }
    auto at = std::ranges::find_if(watched, [&](const Watched& listed) {
      return listed.place == read.observable &&
             listed.through == read.through && listed.path == read_path;
    });
    if (at == watched.end()) {
      at = watched.insert(
          watched.end(), Watched{
                             .place = read.observable,
                             .through = read.through,
                             .path = read_path,
                             .whole = false,
                             .intervals = {}});
    }
    at->reads |= read.reads;
    if (!read_run.has_value()) {
      at->whole = true;
    } else {
      at->intervals.insert(
          at->intervals.end(), intervals.begin(), intervals.end());
    }
  }

  std::vector<Trigger> left;
  const auto leaf = [&](const Watched& place, std::optional<PositionRun> run) {
    Trigger trigger;
    trigger.observable = place.place;
    trigger.through = place.through;
    trigger.part = VariablePart{.path = place.path, .run = run};
    trigger.observation = Observation::OnReaching();
    trigger.reads = place.reads;
    left.push_back(std::move(trigger));
  };
  for (Watched& place : watched) {
    if (place.whole) {
      leaf(place, std::nullopt);
      continue;
    }
    std::ranges::sort(place.intervals);
    std::vector<Interval> merged;
    for (const Interval& interval : place.intervals) {
      if (!merged.empty() && interval.first <= merged.back().second) {
        merged.back().second = std::max(merged.back().second, interval.second);
      } else {
        merged.push_back(interval);
      }
    }
    for (const auto& [lo, hi] : merged) {
      leaf(
          place, PositionRun{
                     .first = static_cast<std::int64_t>(lo),
                     .count = static_cast<std::int64_t>(hi - lo)});
    }
  }
  left.insert(
      left.end(), std::make_move_iterator(compared.begin()),
      std::make_move_iterator(compared.end()));
  reached_ = std::move(left);
  excluded_.clear();
  visited_.clear();
}

void AccessReport::SettleAsReached() {
  std::ranges::sort(reached_, LeafBefore);
  const auto repeated_leaves = std::ranges::unique(reached_, SameLeaf);
  reached_.erase(repeated_leaves.begin(), repeated_leaves.end());
  std::ranges::sort(expiries_);
  const auto repeated_expiries = std::ranges::unique(expiries_);
  expiries_.erase(repeated_expiries.begin(), repeated_expiries.end());
}

void AccessReport::Clear() noexcept {
  reached_.clear();
  expiries_.clear();
  held_.clear();
  excluded_.clear();
  written_.clear();
  visited_.clear();
}

auto AccessReport::VisitedHash::operator()(
    const Visited& visited) const noexcept -> std::size_t {
  std::size_t seed = 0;
  base::HashField(seed, visited.summary);
  base::HashField(seed, visited.on);
  base::HashField(seed, visited.in_action);
  return seed;
}

namespace {

// A body handed a report reads something no wait can watch yet. The body
// compiled whether or not a wait reaches it, so the design's request fails
// here, where one does (LRM 9.4.2).
[[noreturn]] void RefuseReport(std::string_view why, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  throw SimulationError::LimitOfTheTool(
      "waiting on an expression that calls this function is not yet "
      "supported, because {}",
      why);
}

// The address `location` names, from `on`, as a debugger reads a variable's
// location expression: each step is taken on the address the one before it
// reached. What lies there is storage or a run-time class, which nothing
// writes, so nothing is written through the address.
auto Locate(const abi::Location& location, const void* on) -> const void* {
  const void* at = nullptr;
  switch (location.Base()) {
    case support::LocationBase::kObject:
      at = on;
      break;
    case support::LocationBase::kAddress:
      at = location.address;
      break;
  }
  for (const abi::LocationOp& op : location.ops.Entries()) {
    switch (op.Kind()) {
      case support::LocationOpKind::kOffset:
        at = value::Offset(at, static_cast<std::size_t>(op.value));
        break;
      case support::LocationOpKind::kDeref:
        at = *static_cast<const void* const*>(at);
        break;
      case support::LocationOpKind::kRunTimeClassStatics:
        at = RunTimeClassStatics(static_cast<const abi::RunTimeClass*>(at));
        break;
      case support::LocationOpKind::kRunTimeClassInstance:
        at = RunTimeClassInstance(
            static_cast<const abi::RunTimeClass*>(at), op.value);
        break;
      case support::LocationOpKind::kRunTimeClassResolvedClass:
        at = RunTimeClassResolvedClass(
            static_cast<const abi::RunTimeClass*>(at), op.value);
        break;
      case support::LocationOpKind::kRunTimeClassResolvedStatic:
        at = RunTimeClassResolvedStatic(
            static_cast<const abi::RunTimeClass*>(at), op.value);
        break;
      case support::LocationOpKind::kRunTimeClassPrimarySuper:
        at = RunTimeClassPrimarySuper(
            static_cast<const abi::RunTimeClass*>(at), op.value);
        break;
    }
  }
  return at;
}

// Where the report lists what a change of the part wakes, the observation of
// each part of the body's whose value only a comparison tells changed, made
// on the object it runs on.
auto ObservedOn(const abi::AccessSummary& summary, const void* on)
    -> std::vector<Observation> {
  std::vector<Observation> observations(summary.compared_reads.size);
  if (summary.observe != nullptr) {
    summary.observe(on, &observations);
  }
  return observations;
}

// The number `position` stands for on the object `on`: the one it states, or
// the one that object computed as it was constructed.
auto ValueOf(const abi::Position& position, const void* on) -> std::int64_t {
  switch (position.Kind()) {
    case support::PositionKind::kConstant:
      return position.value;
    case support::PositionKind::kField:
      return *static_cast<const std::int64_t*>(Locate(*position.field, on));
  }
  throw InternalError("ValueOf: unknown position kind");
}

// The place a static prefix starts at and the part of it the prefix names, in
// the operands a report is told a part by.
struct PrefixOperands {
  WatchedPlace place;
  std::span<const std::int64_t> steps;
  std::int64_t first = 0;
  std::int64_t count = 0;
};

// The steps are written into `steps`, which the report keeps from one part to
// the next, so the operands returned hold only until the next part is told.
auto OperandsOf(
    const abi::StaticPrefix& prefix, const void* on,
    std::vector<std::int64_t>& steps) -> PrefixOperands {
  steps.clear();
  for (const abi::Position& step : prefix.steps.Entries()) {
    steps.push_back(ValueOf(step, on));
  }
  return PrefixOperands{
      .place = prefix.reports_to(Locate(prefix.storage, on)),
      .steps = steps,
      .first = ValueOf(prefix.first, on),
      .count = ValueOf(prefix.count, on)};
}

// The summary of what a body another object's class gives accesses, as that
// class states it: none is stated only for a body no call of the source names.
auto RequireSummary(const abi::AccessSummary* summary)
    -> const abi::AccessSummary* {
  if (summary == nullptr) {
    throw InternalError(
        "AccessReport: a call names a body whose class states nothing of what "
        "it accesses -- please report this as a bug");
  }
  return summary;
}

// The summary of what the method at `position` among those the class the class
// of `object` extends introduces accesses, as the class of `object` gives it.
auto IntroducedSummaryOf(const void* object, std::uint32_t position)
    -> const abi::AccessSummary* {
  return RequireSummary(
      static_cast<const GcObject*>(object)
          ->definition->summaries.Entries()[position]);
}

// The body a call enters: what it accesses, and what it runs on, null where
// that is nothing.
struct EnteredBody {
  const abi::AccessSummary* summary = nullptr;
  const void* on = nullptr;
};

// The body the call `call`, made by a body run on `on`, enters: the callee
// itself, or the one the class of the object it is made on, or the run-time
// class of the calling code, states at the callee's position.
auto CalleeOf(const abi::CallSite& call, const void* on) -> EnteredBody {
  const void* const at = Locate(call.on, on);
  switch (call.Kind()) {
    case support::CalleeKind::kNamed:
      return {.summary = call.named, .on = at};
    case support::CalleeKind::kPublished:
      return {.summary = IntroducedSummaryOf(at, call.position), .on = at};
    case support::CalleeKind::kThroughInterface:
      return {
          .summary = RequireSummary(
              InterfaceRowOf(
                  static_cast<const GcObject*>(at)->definition, call.interface)
                  .summaries.Entries()[call.position]),
          .on = at};
    case support::CalleeKind::kResolved: {
      const abi::ResolvedMethod& resolved =
          static_cast<const abi::RunTimeClass*>(at)
              ->resolved_methods.Entries()[call.position];
      return {
          .summary = RequireSummary(resolved.accesses),
          .on = resolved.run_time_class};
    }
  }
  throw InternalError("CalleeOf: unknown callee kind");
}

// The summary of what the body a trampoline run on `on` enters accesses. That
// body reaches what it accesses through what the trampoline was handed, so its
// summary is read on `on` too; the receiver only says whose class gives the
// body.
auto EnteredBy(const abi::Trampoline& trampoline, const void* on)
    -> const abi::AccessSummary* {
  return IntroducedSummaryOf(
      Locate(trampoline.receiver, on), trampoline.position);
}

}  // namespace

void AccessReport::ReportAccesses(
    const abi::AccessSummary* summary, const void* on) {
  ReportBody(summary, on, false);
}

void AccessReport::ReportBody(
    const abi::AccessSummary* summary, const void* on, bool in_action) {
  if (summary->trampoline != nullptr) {
    ReportBody(EnteredBy(*summary->trampoline, on), on, in_action);
    return;
  }
  const bool lists = CollectsAList();
  if (summary->unreportable != nullptr) {
    if (lists) {
      RefuseReport(
          summary->unreportable->why,
          base::SourceLocation(summary->unreportable->at));
    }
    return;
  }
  const auto tell = [&](auto statement, const abi::StaticPrefix& prefix) {
    const PrefixOperands part = OperandsOf(prefix, on, steps_);
    (this->*statement)(part.place, part.steps, part.first, part.count);
  };
  // What is excluded is taken out of what the list reads (LRM 9.2.2.2.1): a
  // static the body declares, and a part a nonblocking assignment writes all
  // of. A write that lands as the body runs is stated written, which excludes
  // it as well where it writes all of its part.
  if (lists && !in_action) {
    AddReads(*summary, on);
  }
  if (lists) {
    for (const abi::StaticPrefix& declared :
         summary->declared_statics.Entries()) {
      tell(&AccessReport::Exclude, declared);
    }
  }
  for (const abi::WrittenPart& written : summary->writes.Entries()) {
    const bool whole = [&] {
      switch (written.Reach()) {
        case support::WriteReach::kWhole:
          return true;
        case support::WriteReach::kSomewhereInside:
          return false;
      }
      throw InternalError("AccessReport::ReportAccesses: unknown WriteReach");
    }();
    switch (written.Lands()) {
      case support::WriteLands::kAsTheBodyRuns:
        tell(
            whole ? &AccessReport::AddWritten
                  : &AccessReport::AddWrittenSomewhereInside,
            written.prefix);
        break;
      case support::WriteLands::kInTheNbaRegion:
        if (lists && whole) tell(&AccessReport::Exclude, written.prefix);
        break;
    }
  }
  // Only a body a call reaches is kept, so a body making no call keeps
  // nothing. The body the report starts from, were it reached again, would
  // state again only what it already stated.
  for (const abi::CallSite& call : summary->calls.Entries()) {
    const EnteredBody callee = CalleeOf(call, on);
    const Visited reached{
        .summary = callee.summary,
        .on = callee.on,
        .in_action = in_action || call.in_action};
    if (visited_.insert(reached).second) {
      ReportBody(callee.summary, callee.on, reached.in_action);
    }
  }
}

void AccessReport::AddReads(const abi::AccessSummary& summary, const void* on) {
  for (const abi::StaticPrefix& read : summary.reads.Entries()) {
    const PrefixOperands part = OperandsOf(read, on, steps_);
    Add(part.place, part.steps, part.first, part.count);
  }
  const std::span<const abi::StaticPrefix> compared =
      summary.compared_reads.Entries();
  const std::vector<Observation> observations = ObservedOn(summary, on);
  for (std::size_t i = 0; i < compared.size(); ++i) {
    const PrefixOperands part = OperandsOf(compared[i], on, steps_);
    AddCompared(
        part.place, part.steps, part.first, part.count, observations[i]);
  }
}

void AccessReport::ReportCellsRead(
    const abi::AccessSummary* summary, const void* on) {
  if (summary->trampoline != nullptr) {
    ReportCellsRead(EnteredBy(*summary->trampoline, on), on);
    return;
  }
  if (summary->unreportable != nullptr) {
    RefuseReport(
        summary->unreportable->why,
        base::SourceLocation(summary->unreportable->at));
  }
  for (const value::ConstantSpan<abi::StaticPrefix> parts :
       {summary->reads, summary->compared_reads}) {
    for (const abi::StaticPrefix& read : parts.Entries()) {
      const PrefixOperands part = OperandsOf(read, on, steps_);
      Add(part.place, part.steps, part.first, part.count);
    }
  }
}

auto AccessReport::UsesOf(const abi::AccessSummary* summary, const void* on)
    -> std::optional<BodyUses> {
  BodyUses uses;
  std::unordered_set<Visited, VisitedHash> visited;
  std::vector<std::int64_t> steps;
  if (!AddUses(uses, visited, steps, summary, on)) {
    return std::nullopt;
  }
  std::ranges::sort(uses.places);
  const auto repeated = std::ranges::unique(uses.places);
  uses.places.erase(repeated.begin(), repeated.end());
  return uses;
}

auto AccessReport::AddUses(
    BodyUses& uses, std::unordered_set<Visited, VisitedHash>& visited,
    std::vector<std::int64_t>& steps, const abi::AccessSummary* summary,
    const void* on) -> bool {
  if (summary->trampoline != nullptr) {
    return AddUses(
        uses, visited, steps, EnteredBy(*summary->trampoline, on), on);
  }
  if (!summary->only_accesses_storage || summary->unreportable != nullptr) {
    return false;
  }
  for (const value::ConstantSpan<abi::StaticPrefix> parts :
       {summary->reads, summary->compared_reads}) {
    for (const abi::StaticPrefix& read : parts.Entries()) {
      Observable* const place = OperandsOf(read, on, steps).place.ReportedTo();
      if (place == nullptr) {
        return false;
      }
      uses.places.push_back(place);
    }
  }
  for (const abi::WrittenPart& written : summary->writes.Entries()) {
    switch (written.Lands()) {
      case support::WriteLands::kAsTheBodyRuns:
        return false;
      case support::WriteLands::kInTheNbaRegion:
        break;
    }
    const PrefixOperands part = OperandsOf(written.prefix, on, steps);
    Observable* const place = part.place.ReportedTo();
    if (place == nullptr) {
      return false;
    }
    uses.places.push_back(place);
    uses.scheduled.push_back(
        PartOfPlace{
            .place = place,
            .part = PartAt(part.place, part.steps, part.first, part.count)});
  }
  for (const abi::CallSite& call : summary->calls.Entries()) {
    const EnteredBody callee = CalleeOf(call, on);
    if (visited.insert(Visited{.summary = callee.summary, .on = callee.on})
            .second &&
        !AddUses(uses, visited, steps, callee.summary, callee.on)) {
      return false;
    }
  }
  return true;
}

auto AccessReport::PartsOfVariablesWritten(
    const abi::AccessSummary& summary, void* on)
    -> std::vector<PartOfVariable> {
  std::vector<PartOfVariable> parts;
  std::vector<VariablePart> watched;
  // Two parts a path stops short of may differ in what it leaves out.
  const auto is_among_them = [&](const WatchedPlace& place,
                                 const VariablePart& part) {
    return !part.path.IsInexact() &&
           std::ranges::any_of(
               std::views::zip(parts, watched), [&](const auto& each) {
                 const auto& [other, of_other] = each;
                 return other.place.Word() == place.Word() &&
                        of_other.path == part.path && of_other.run == part.run;
               });
  };
  for (const abi::WrittenPart& written : summary.writes.Entries()) {
    const WatchedPlace place =
        written.prefix.reports_to(Locate(written.prefix.storage, on));
    std::visit(
        Overloaded{
            // Only a reference to an element of a dynamically sized value lies
            // there, and a port is connected to none (LRM 6.21).
            [](std::monostate) {
              throw InternalError(
                  "AccessReport::PartsOfVariablesWritten: a name of the design "
                  "lies in storage whose changes are told to nobody -- please "
                  "report this as a bug");
            },
            [&](Observable*) {
              VariablePart part = LeafOf(written.prefix, on).part;
              if (!is_among_them(place, part)) {
                parts.push_back({.place = place, .prefix = &written.prefix});
                watched.push_back(part);
              }
            },
            [](ConnectableNet*) {}},
        place.WrittenTo());
  }
  return parts;
}

auto AccessReport::LeafOf(const abi::StaticPrefix& prefix, void* on)
    -> Trigger {
  std::vector<std::int64_t> steps;
  const PrefixOperands part = OperandsOf(prefix, on, steps);
  return {part.place, Observation{}, part.steps, part.first, part.count};
}

auto AccessReport::EvaluatesAsConstant() const -> std::int64_t {
  switch (purpose_) {
    case Purpose::kConstantEvaluation:
      return 1;
    case Purpose::kWaitedEvaluation:
    case Purpose::kImplicitList:
    case Purpose::kReads:
    case Purpose::kWrites:
      return 0;
  }
  throw InternalError("AccessReport::EvaluatesAsConstant: unknown purpose");
}

auto AccessReport::CollectsAList() const -> bool {
  switch (purpose_) {
    case Purpose::kImplicitList:
      return true;
    case Purpose::kReads:
    case Purpose::kWaitedEvaluation:
    case Purpose::kConstantEvaluation:
    case Purpose::kWrites:
      return false;
  }
  throw InternalError("AccessReport::CollectsAList: unknown purpose");
}

void AccessReport::BeginEvaluation(RuntimeEffects& effects) {
  displaced_ = std::exchange(effects.Running().evaluation_report, this);
}

// The end runs on every way out of the evaluation, one of which is the frame
// being released where it stands as the run ends, with nothing running.
void AccessReport::EndEvaluation(RuntimeEffects& effects) noexcept {
  if (RunningState* running = effects.TryRunning(); running != nullptr) {
    running->evaluation_report = displaced_;
  }
}

auto EvaluationInProgress(RuntimeEffects& effects) -> AccessReport* {
  RunningState* running = effects.TryRunning();
  return running == nullptr ? nullptr : running->evaluation_report;
}

void StoreObservation(
    void* observations, std::int64_t index, Observation observation) {
  static_cast<std::vector<Observation>*>(observations)
      ->at(static_cast<std::size_t>(index)) = std::move(observation);
}

}  // namespace lyra::runtime
