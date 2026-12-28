#include "lyra/runtime/job_queue.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/sim_time.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/tuple.hpp"

namespace lyra::runtime {

namespace {

// How a call went (LRM Table 20-11). Its last code, that memory ran out, is
// never answered: a queue takes memory for the jobs it holds and not for its
// maximum length, so creating one does not run out for the length asked.
enum class QueueStatus : std::uint8_t {
  kOk,
  kFull,
  kUndefinedId,
  kEmpty,
  kUnsupportedType,
  kLengthNotPositive,
  kDuplicateId,
};

auto StatusValue(QueueStatus status) -> value::Int {
  switch (status) {
    case QueueStatus::kOk:
      return value::Int::FromInt(0);
    case QueueStatus::kFull:
      return value::Int::FromInt(1);
    case QueueStatus::kUndefinedId:
      return value::Int::FromInt(2);
    case QueueStatus::kEmpty:
      return value::Int::FromInt(3);
    case QueueStatus::kUnsupportedType:
      return value::Int::FromInt(4);
    case QueueStatus::kLengthNotPositive:
      return value::Int::FromInt(5);
    case QueueStatus::kDuplicateId:
      return value::Int::FromInt(6);
  }
  throw InternalError("StatusValue: unknown QueueStatus");
}

// The number an argument holds, absent where a bit of it is x or z.
auto KnownNumber(const value::Integer& argument)
    -> std::optional<std::int64_t> {
  if (argument.HasUnknown()) return std::nullopt;
  return argument.ToInt64();
}

// The order a queue type asks for (LRM Table 20-9).
auto OrderOfType(const value::Integer& type) -> std::optional<JobOrder> {
  const std::optional<std::int64_t> code = KnownNumber(type);
  if (code == 1) return JobOrder::kFirstInFirstOut;
  if (code == 2) return JobOrder::kLastInFirstOut;
  return std::nullopt;
}

auto FindQueue(RuntimeEffects& runtime, const value::Integer& id) -> JobQueue* {
  const std::optional<std::int64_t> named = KnownNumber(id);
  return named.has_value() ? runtime.JobQueues().Find(*named) : nullptr;
}

auto CountValue(std::size_t count) -> value::Time {
  return value::Time::FromInt(static_cast<std::int64_t>(count));
}

// A stretch of time in the caller's unit, x where there is none.
auto TimeValue(
    const RuntimeEffects& runtime, std::int8_t unit_power,
    std::optional<SimTime> ticks) -> value::Time {
  if (!ticks.has_value()) return value::Time{};
  return value::Time::FromInt(
      static_cast<std::int64_t>(
          TicksToSteps(*ticks, unit_power, runtime.GlobalPrecisionPower())));
}

auto TimeValue(
    const RuntimeEffects& runtime, std::int8_t unit_power,
    std::optional<MeanTime> mean) -> value::Time {
  if (!mean.has_value()) return value::Time{};
  // Dividing by the count and by the unit at once leaves one rounding, a half
  // up. A real would hold neither a long total nor the quotient exactly.
  const int coarser_by = unit_power - runtime.GlobalPrecisionPower();
  const TotalTime dividend =
      mean->total * MultiplyByPowerOfTen(1, std::max(-coarser_by, 0));
  const TotalTime divisor = static_cast<TotalTime>(mean->count) *
                            MultiplyByPowerOfTen(1, std::max(coarser_by, 0));
  const TotalTime remainder = dividend % divisor;
  const TotalTime steps =
      (dividend / divisor) + (remainder >= divisor - remainder ? 1 : 0);
  return value::Time::FromInt(static_cast<std::int64_t>(steps));
}

}  // namespace

JobQueue::JobQueue(JobOrder order, std::size_t max_length)
    : order_(order), max_length_(max_length) {
}

void JobQueue::Add(
    const value::Integer& job_id, const value::Integer& inform_id,
    SimTime now) {
  jobs_.push_back({.job_id = job_id, .inform_id = inform_id, .added = now});
  greatest_length_ = std::max(greatest_length_, jobs_.size());
  if (added_ == 0) first_added_ = now;
  last_added_ = now;
  ++added_;
}

auto JobQueue::Remove(SimTime now) -> QueuedJob {
  QueuedJob job;
  switch (order_) {
    case JobOrder::kFirstInFirstOut:
      job = jobs_.front();
      jobs_.pop_front();
      break;
    case JobOrder::kLastInFirstOut:
      job = jobs_.back();
      jobs_.pop_back();
      break;
  }
  const SimTime waited = now - job.added;
  shortest_wait_ = std::min(shortest_wait_.value_or(waited), waited);
  waits_ended_.total += waited;
  ++waits_ended_.count;
  return job;
}

auto JobQueue::MeanInterarrivalTime() const -> std::optional<MeanTime> {
  if (added_ < 2) return std::nullopt;
  // The times between arrivals run on from one another, so they sum to the
  // time from the first to the last.
  return MeanTime{.total = last_added_ - first_added_, .count = added_ - 1};
}

auto JobQueue::MeanWait() const -> std::optional<MeanTime> {
  if (waits_ended_.count == 0) return std::nullopt;
  return waits_ended_;
}

auto JobQueue::LongestWaitOfJobsHeld(SimTime now) const
    -> std::optional<SimTime> {
  if (jobs_.empty()) return std::nullopt;
  return now - jobs_.front().added;
}

auto JobQueues::Create(std::int64_t id, JobOrder order, std::size_t max_length)
    -> bool {
  return by_id_.try_emplace(id, order, max_length).second;
}

auto JobQueues::Find(std::int64_t id) -> JobQueue* {
  const auto found = by_id_.find(id);
  return found == by_id_.end() ? nullptr : &found->second;
}

auto InitializeJobQueue(
    RuntimeEffects& runtime, const value::Integer& id,
    const value::Integer& type, const value::Integer& max_length)
    -> value::Tuple<value::Int> {
  const auto create = [&] {
    const std::optional<std::int64_t> named = KnownNumber(id);
    if (!named.has_value()) return QueueStatus::kUndefinedId;
    const std::optional<JobOrder> order = OrderOfType(type);
    if (!order.has_value()) return QueueStatus::kUnsupportedType;
    const std::int64_t length = KnownNumber(max_length).value_or(0);
    if (length <= 0) return QueueStatus::kLengthNotPositive;
    return runtime.JobQueues().Create(
               *named, *order, static_cast<std::size_t>(length))
               ? QueueStatus::kOk
               : QueueStatus::kDuplicateId;
  };
  return {{{StatusValue(create())}}};
}

auto AddJob(
    RuntimeEffects& runtime, const value::Integer& id,
    const value::Integer& job_id, const value::Integer& inform_id)
    -> value::Tuple<value::Int> {
  JobQueue* const queue = FindQueue(runtime, id);
  if (queue == nullptr) return {{{StatusValue(QueueStatus::kUndefinedId)}}};
  if (queue->IsFull()) return {{{StatusValue(QueueStatus::kFull)}}};
  queue->Add(job_id, inform_id, runtime.Now());
  return {{{StatusValue(QueueStatus::kOk)}}};
}

auto RemoveJob(RuntimeEffects& runtime, const value::Integer& id)
    -> value::Tuple<value::Integer, value::Integer, value::Int> {
  const auto answer = [](const QueuedJob& job, QueueStatus status) {
    return value::Tuple<value::Integer, value::Integer, value::Int>{
        {{job.job_id}, {job.inform_id}, {StatusValue(status)}}};
  };
  JobQueue* const queue = FindQueue(runtime, id);
  if (queue == nullptr) return answer({}, QueueStatus::kUndefinedId);
  if (queue->IsEmpty()) return answer({}, QueueStatus::kEmpty);
  return answer(queue->Remove(runtime.Now()), QueueStatus::kOk);
}

auto IsJobQueueFull(RuntimeEffects& runtime, const value::Integer& id)
    -> value::Tuple<value::Int, value::Int> {
  const JobQueue* const queue = FindQueue(runtime, id);
  return {
      {{value::Int::FromBool(queue != nullptr && queue->IsFull())},
       {StatusValue(
           queue != nullptr ? QueueStatus::kOk : QueueStatus::kUndefinedId)}}};
}

auto ExamineJobQueue(
    RuntimeEffects& runtime, const value::Integer& id,
    const value::Integer& statistic, std::int64_t unit_power,
    base::SourceLocation at) -> value::Tuple<value::Time, value::Int> {
  const base::SourceLocationScope bound(at);
  const auto answer = [](const value::Time& value, QueueStatus status) {
    return value::Tuple<value::Time, value::Int>{
        {{value}, {StatusValue(status)}}};
  };
  const JobQueue* const queue = FindQueue(runtime, id);
  if (queue == nullptr) {
    return answer(value::Time{}, QueueStatus::kUndefinedId);
  }
  const std::optional<std::int64_t> code = KnownNumber(statistic);
  if (!code.has_value()) {
    throw SimulationError("'$q_exam' is asked for a statistic that is unknown");
  }
  const auto unit = static_cast<std::int8_t>(unit_power);
  // LRM Table 20-10.
  switch (*code) {
    case 1:
      return answer(CountValue(queue->Length()), QueueStatus::kOk);
    case 2:
      return answer(
          TimeValue(runtime, unit, queue->MeanInterarrivalTime()),
          QueueStatus::kOk);
    case 3:
      return answer(CountValue(queue->GreatestLength()), QueueStatus::kOk);
    case 4:
      return answer(
          TimeValue(runtime, unit, queue->ShortestWait()), QueueStatus::kOk);
    case 5:
      return answer(
          TimeValue(runtime, unit, queue->LongestWaitOfJobsHeld(runtime.Now())),
          QueueStatus::kOk);
    case 6:
      return answer(
          TimeValue(runtime, unit, queue->MeanWait()), QueueStatus::kOk);
    default:
      throw SimulationError("'$q_exam' has no statistic {}", *code);
  }
}

}  // namespace lyra::runtime
