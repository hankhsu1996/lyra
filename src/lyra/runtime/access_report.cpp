#include "lyra/runtime/access_report.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <memory>
#include <optional>
#include <span>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/trigger.hpp"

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

auto AccessReport::ForImplicitList() -> AccessReport {
  return AccessReport{Purpose::kImplicitList};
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
// change an interval leaves of it.
void AccessReport::Add(
    WatchedPlace place, std::span<const std::int64_t> steps, std::int64_t first,
    std::int64_t count) {
  reached_.emplace_back(place, Observation::OnReaching(), steps, first, count);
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
      std::span<const std::int64_t>{}, 0, 0);
}

void AccessReport::AddExpiry(
    IntrusiveList<WaitMembership>& expiry, std::shared_ptr<void> referent) {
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
            static_cast<std::uint64_t>(entry_run->first) <=
                read_path.Steps()[entry_depth] &&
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
  base::HashField(seed, visited.form);
  base::HashField(seed, visited.on);
  return seed;
}

auto AccessReport::Visit(const char* form, const void* on) -> std::int64_t {
  return visited_.insert(Visited{.form = form, .on = on}).second ? 1 : 0;
}

auto AccessReport::RunsTheBody() const -> std::int64_t {
  switch (purpose_) {
    case Purpose::kWaitedEvaluation:
    case Purpose::kConstantEvaluation:
      return 1;
    case Purpose::kImplicitList:
    case Purpose::kWrites:
      return 0;
  }
  throw InternalError("AccessReport::RunsTheBody: unknown purpose");
}

auto AccessReport::StatesReads() const -> std::int64_t {
  switch (purpose_) {
    case Purpose::kWaitedEvaluation:
    case Purpose::kImplicitList:
      return 1;
    case Purpose::kConstantEvaluation:
    case Purpose::kWrites:
      return 0;
  }
  throw InternalError("AccessReport::StatesReads: unknown purpose");
}

auto AccessReport::EvaluatesAsConstant() const -> std::int64_t {
  switch (purpose_) {
    case Purpose::kConstantEvaluation:
      return 1;
    case Purpose::kWaitedEvaluation:
    case Purpose::kImplicitList:
    case Purpose::kWrites:
      return 0;
  }
  throw InternalError("AccessReport::EvaluatesAsConstant: unknown purpose");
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

void RefuseReport(std::string_view why, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  throw SimulationError::LimitOfTheTool(
      "waiting on an expression that calls this function is not yet "
      "supported, because {}",
      why);
}

}  // namespace lyra::runtime
