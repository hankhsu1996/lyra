#include "lyra/value/queue_type.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>

#include "lyra/base/internal_error.hpp"
#include "lyra/value/container_core.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::value {

namespace {

auto CoreOf(const void* queue) -> const QueueCore& {
  return *static_cast<const QueueCore*>(queue);
}

auto StorageAt(const QueueCore& core, std::size_t index) -> void* {
  if (index >= core.count) {
    throw InternalError(
        "the element of a queue is asked at an index past its last -- "
        "please report this as a bug");
  }
  return QueueGetUnchecked(core, index);
}

}  // namespace

auto QueueType::Count(const void* queue) -> std::size_t {
  return CoreOf(queue).count;
}

auto QueueType::MaxSize(const void* queue) -> std::int64_t {
  return CoreOf(queue).MaxSize();
}

auto QueueType::GetUnchecked(const void* queue, std::size_t index) -> const
    void* {
  return StorageAt(CoreOf(queue), index);
}

auto QueueType::GetUnchecked(void* queue, std::size_t index) -> void* {
  return StorageAt(CoreOf(queue), index);
}

namespace {

// The element a path's step names in the queue at `queue`, read or written as
// `Bytes` is; none past the last. Only a queue type's table names this, so the
// type it is handed opens that record.
template <class Part, class Bytes>
auto ElementAtStep(const ValueType& type, Bytes* queue, std::uint32_t step)
    -> Part {
  if (step >= QueueType::Count(queue)) {
    return {.at = nullptr, .type = nullptr};
  }
  return {
      .at = QueueType::GetUnchecked(queue, step),
      .type = &std::bit_cast<const QueueType*>(&type)->ElementType().Type()};
}

}  // namespace

extern "C" {
constinit const StepWitnessTable lyra_rt_queue_step_witness_table{
    .part = &ElementAtStep<ValuePart, const void>,
    .part_mut = &ElementAtStep<ValuePartMut, void>};
}

}  // namespace lyra::value
