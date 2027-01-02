#include <array>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <new>

#include "lyra/runtime/net.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/support/strength_level.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "tests/base/written_at.hpp"

// What an ordinary net costs beside its own size. The size of a class says
// nothing of what its members point to, so a part every net came to allocate
// would pass a check of the size alone. The allocation functions of this
// program count the blocks not yet given back ([new.delete.single]), which is
// why these tests are a program of their own.
namespace {

class LiveBlocks {
 public:
  static void Taken() {
    ++count_;
  }
  static void GivenBack() {
    --count_;
  }
  [[nodiscard]] static auto Count() -> std::size_t {
    return count_;
  }

 private:
  static constinit thread_local std::size_t count_;
};

constinit thread_local std::size_t LiveBlocks::count_ = 0;

auto Allocate(std::size_t size, std::size_t alignment) -> void* {
  void* const allocated = LyraHostAllocate(size, alignment);
  if (allocated == nullptr) {
    throw std::bad_alloc();
  }
  LiveBlocks::Taken();
  return allocated;
}

void Release(void* block) noexcept {
  if (block == nullptr) {
    return;
  }
  LiveBlocks::GivenBack();
  LyraHostRelease(block);
}

}  // namespace

// The array and the nothrow forms are the C++ library's, defined in terms of
// these.
auto operator new(std::size_t size) -> void* {
  return Allocate(size, alignof(std::max_align_t));
}

auto operator new(std::size_t size, std::align_val_t alignment) -> void* {
  return Allocate(size, static_cast<std::size_t>(alignment));
}

void operator delete(void* block) noexcept {
  Release(block);
}

void operator delete(
    void* block, [[maybe_unused]] std::align_val_t alignment) noexcept {
  Release(block);
}

void operator delete(void* block, [[maybe_unused]] std::size_t size) noexcept {
  Release(block);
}

void operator delete(
    void* block, [[maybe_unused]] std::size_t size,
    [[maybe_unused]] std::align_val_t alignment) noexcept {
  Release(block);
}

namespace {

using lyra::runtime::ResolvedNet;
using lyra::support::StrengthLevel;
using lyra::value::FourStateBit;

// How many blocks `Count` nets hold once the design is resolved and each shows
// a value, each a wire with one driver, of the whole of it at one strength.
template <std::size_t Count>
auto BlocksHeldByWiresWithOneDriver() -> std::size_t {
  using Bit = lyra::value::LogicVector<1>;
  constexpr auto kStrong = static_cast<std::int64_t>(StrengthLevel::kStrong);
  constexpr std::array<std::uint64_t, Bit::kWords> kOne{1};
  constexpr std::array<std::uint64_t, Bit::kWords> kKnown{};
  lyra::runtime::Runtime run;
  const std::size_t before = LiveBlocks::Count();
  std::array<ResolvedNet<Bit>, Count> nets;
  for (ResolvedNet<Bit>& net : nets) {
    net.InitializeTriState(
        static_cast<std::int64_t>(FourStateBit::kHighImpedance), 0);
    auto driver =
        net.AttachWholeDriver(kStrong, kStrong, lyra::test::kWrittenAt);
    driver.Set(Bit::FromWords(kOne, kKnown));
  }
  run.EndResolution();
  return LiveBlocks::Count() - before;
}

TEST(NetAllocation, AWireWithOneDriverHoldsNothingBesideItself) {
  EXPECT_EQ(
      BlocksHeldByWiresWithOneDriver<64>(),
      BlocksHeldByWiresWithOneDriver<1>());
}

}  // namespace
