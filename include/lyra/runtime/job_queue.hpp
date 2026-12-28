#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <optional>
#include <unordered_map>

#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/tuple.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// Which job a queue gives up next (LRM Table 20-9).
enum class JobOrder : std::uint8_t { kFirstInFirstOut, kLastInFirstOut };

// A job in a queue: the two integers it was added with, which the design gets
// back bit for bit, and when it was added.
struct QueuedJob {
  value::Integer job_id;
  value::Integer inform_id;
  SimTime added = 0;
};

// A sum of stretches of time, each of which may be nearly as long as a time can
// be, so that the sum is wider than one.
using TotalTime = unsigned __int128;

// An average over `count` stretches of time, kept as their sum so that it is
// rounded once, where it is answered.
struct MeanTime {
  TotalTime total = 0;
  std::uint64_t count = 0;
};

// One queue of LRM 20.15 and the statistics of Table 20-10, each kept up as
// jobs come and go, so none costs more for a longer history. Times are in ticks
// of the run. A statistic no job has given yet is absent.
class JobQueue {
 public:
  JobQueue(JobOrder order, std::size_t max_length);

  [[nodiscard]] auto IsFull() const -> bool {
    return jobs_.size() >= max_length_;
  }
  [[nodiscard]] auto IsEmpty() const -> bool {
    return jobs_.empty();
  }

  // Takes a job in at `now`; the queue is not full.
  void Add(
      const value::Integer& job_id, const value::Integer& inform_id,
      SimTime now);
  // Gives up the next job at `now`; the queue is not empty.
  auto Remove(SimTime now) -> QueuedJob;

  [[nodiscard]] auto Length() const -> std::size_t {
    return jobs_.size();
  }
  // The most jobs it has held at once.
  [[nodiscard]] auto GreatestLength() const -> std::size_t {
    return greatest_length_;
  }
  // The time between one job added and the next.
  [[nodiscard]] auto MeanInterarrivalTime() const -> std::optional<MeanTime>;
  // The waits of the jobs removed, which are the waits that have ended.
  [[nodiscard]] auto ShortestWait() const -> std::optional<SimTime> {
    return shortest_wait_;
  }
  [[nodiscard]] auto MeanWait() const -> std::optional<MeanTime>;
  // The wait so far of the job longest in the queue.
  [[nodiscard]] auto LongestWaitOfJobsHeld(SimTime now) const
      -> std::optional<SimTime>;

 private:
  JobOrder order_;
  // It bounds the jobs and reserves nothing for them.
  std::size_t max_length_;
  // In the order they were added, whichever end they leave from.
  std::deque<QueuedJob> jobs_;
  std::size_t greatest_length_ = 0;
  std::uint64_t added_ = 0;
  SimTime first_added_ = 0;
  SimTime last_added_ = 0;
  MeanTime waits_ended_;
  std::optional<SimTime> shortest_wait_;
};

// The queues of a run by the id each was created under, which names one queue
// wherever in the design it is written (LRM 20.15.1).
class JobQueues {
 public:
  // Creates the queue `id` names, or answers false where there is one already,
  // which it leaves as it was.
  auto Create(std::int64_t id, JobOrder order, std::size_t max_length) -> bool;
  // The queue `id` names, null where none was created.
  [[nodiscard]] auto Find(std::int64_t id) -> JobQueue*;

 private:
  std::unordered_map<std::int64_t, JobQueue> by_id_;
};

// The calls of LRM 20.15, each answering with what it returns, where it is a
// function, and then its output arguments in the order they are written, the
// status of Table 20-11 last. An output with nothing to hold is x, as an
// `integer` nothing assigned is (LRM Table 6-7). An id with an x or z bit names
// no queue.

// $q_initialize (LRM 20.15.1). Where several things are wrong, the first of
// Table 20-11's codes for them is answered.
auto InitializeJobQueue(
    RuntimeEffects& runtime, const value::Integer& id,
    const value::Integer& type, const value::Integer& max_length)
    -> value::Tuple<value::Int>;

// $q_add (LRM 20.15.2).
auto AddJob(
    RuntimeEffects& runtime, const value::Integer& id,
    const value::Integer& job_id, const value::Integer& inform_id)
    -> value::Tuple<value::Int>;

// $q_remove (LRM 20.15.3): the job_id and the inform_id of the job removed.
auto RemoveJob(RuntimeEffects& runtime, const value::Integer& id)
    -> value::Tuple<value::Integer, value::Integer, value::Int>;

// $q_full (LRM 20.15.4): 1 where the queue is full, and otherwise 0.
auto IsJobQueueFull(RuntimeEffects& runtime, const value::Integer& id)
    -> value::Tuple<value::Int, value::Int>;

// $q_exam (LRM 20.15.5): the statistic of Table 20-10 `statistic` names. The
// standard states no unit for one that is a time, so it is answered as `$time`
// answers the time, in steps of 10^`unit_power` seconds rounded to the nearest
// (LRM 20.3.1), and at the width of a time, so a long one is whole. A code the
// table does not have fails the design at `at`.
auto ExamineJobQueue(
    RuntimeEffects& runtime, const value::Integer& id,
    const value::Integer& statistic, std::int64_t unit_power,
    base::SourceLocation at) -> value::Tuple<value::Time, value::Int>;

}  // namespace lyra::runtime
