#include "lyra/base/memory_watch.hpp"

#include <cstdlib>
#include <new>

#include "lyra/base/fault_watch.hpp"

namespace lyra::base {

namespace {

auto RefusalHook() -> EndingHook& {
  static EndingHook hook = [] noexcept {};
  return hook;
}

}  // namespace

void InstallOutOfMemoryHandler(EndingHook on_refusal) {
  RefusalHook() = on_refusal;
  std::set_new_handler(EndForLackOfMemory);
}

void EndForLackOfMemory() {
  RefusalHook()();
  std::_Exit(EXIT_FAILURE);
}

}  // namespace lyra::base
