#include "lyra/runtime/value_dump.hpp"

#include <array>
#include <atomic>
#include <chrono>
#include <cstdint>
#include <format>
#include <functional>
#include <gtest/gtest.h>
#include <memory>
#include <mutex>
#include <stdexcept>
#include <string>
#include <string_view>
#include <system_error>
#include <thread>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/dump_scope_kind.hpp"
#include "lyra/runtime/dump_writer.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/scope.hpp"
#include "tests/base/written_at.hpp"

namespace {

using lyra::InternalError;
using lyra::SimulationError;
using lyra::runtime::DumpCheckpoint;
using lyra::runtime::DumpCode;
using lyra::runtime::DumpScopeKind;
using lyra::runtime::DumpSelection;
using lyra::runtime::DumpValue;
using lyra::runtime::DumpVarDeclaration;
using lyra::runtime::DumpWriter;
using lyra::runtime::Runtime;
using lyra::runtime::Scope;
using lyra::runtime::SourceLocationText;
using lyra::runtime::ValueDump;
using lyra::test::kWrittenAt;

// What a format was handed, one line a call, and what it does meanwhile:
// waits at its first checkpoint until `opened` is set, refuses everything once
// `refusing` is, and runs `breaking` on the thread writing the file when it is
// asked to flush.
struct Handed {
  std::mutex mutex;
  std::vector<std::string> calls;
  std::atomic<bool> opened = true;
  std::error_code refusing;
  std::function<void()> breaking = [] {};
};

class RecordingWriter final : public DumpWriter {
 public:
  explicit RecordingWriter(Handed& handed) : handed_(&handed) {
  }

  void Timescale(std::int8_t precision_power) override {
    Record(std::format("timescale {}", precision_power));
  }
  void Scope(DumpScopeKind kind, std::string_view name) override {
    Record(std::format("scope {} {}", std::to_underlying(kind), name));
  }
  void Upscope() override {
    Record("upscope");
  }
  void Var(DumpCode code, const DumpVarDeclaration& variable) override {
    Record(std::format("var {} {}", code.value, variable.name));
  }
  void EndDefinitions() override {
    Record("enddefinitions");
  }
  void Time(lyra::SimTime time) override {
    Record(std::format("#{}", time));
  }
  void Change(DumpCode code, const DumpValue& value) override {
    Record(std::format("change {} {}", code.value, value.index()));
  }
  void BeginCheckpoint(DumpCheckpoint checkpoint) override {
    while (!handed_->opened.load()) {
      std::this_thread::sleep_for(std::chrono::milliseconds{1});
    }
    Record(std::string(Spelled(checkpoint)));
  }
  void EndCheckpoint() override {
  }
  void Comment(std::string_view text) override {
    Record(std::format("comment {}", text));
  }
  void Flush() override {
    handed_->breaking();
    Record("flush");
  }
  void Close() override {
    Record("close");
  }
  void LimitTo(std::uint64_t bytes) override {
    Record(std::format("limit {}", bytes));
  }
  [[nodiscard]] auto ReachedLimit() const -> bool override {
    return false;
  }
  [[nodiscard]] auto Refused() const -> std::error_code override {
    const std::scoped_lock lock(handed_->mutex);
    return handed_->refusing;
  }

 private:
  static auto Spelled(DumpCheckpoint checkpoint) -> std::string_view {
    switch (checkpoint) {
      case DumpCheckpoint::kDumpvars:
        return "dumpvars";
      case DumpCheckpoint::kDumpall:
        return "dumpall";
      case DumpCheckpoint::kDumpon:
        return "on";
      case DumpCheckpoint::kDumpoff:
        return "off";
    }
    return "unknown checkpoint";
  }

  void Record(std::string call) {
    const std::scoped_lock lock(handed_->mutex);
    handed_->calls.push_back(std::move(call));
  }

  Handed* handed_;
};

auto CallsOf(Handed& handed) -> std::vector<std::string> {
  const std::scoped_lock lock(handed.mutex);
  return handed.calls;
}

auto DumpWritingTo(Handed& handed, lyra::base::SourceLocation asked_at = {})
    -> std::unique_ptr<ValueDump> {
  return std::make_unique<ValueDump>(
      std::make_unique<RecordingWriter>(handed), -9, "recorded.vcd", asked_at);
}

// A writer that falls far behind makes the simulation wait for room, and what
// it is handed is everything recorded, in the order it was recorded.
TEST(ValueDumpTest, AWriterBehindHoldsTheSimulationBackAndLosesNothing) {
  Handed handed;
  handed.opened = false;
  const std::unique_ptr<ValueDump> dump = DumpWritingTo(handed);
  std::jthread opener([&] {
    std::this_thread::sleep_for(std::chrono::milliseconds{50});
    handed.opened = true;
  });
  constexpr lyra::SimTime kToggles = 3000;
  for (lyra::SimTime i = 0; i < kToggles; ++i) {
    dump->Off(2 * i);
    dump->On((2 * i) + 1);
  }
  dump->Close(2 * kToggles);

  std::vector<std::string> expected = {"timescale -9"};
  for (lyra::SimTime i = 0; i < kToggles; ++i) {
    expected.push_back(std::format("#{}", 2 * i));
    expected.emplace_back("off");
    expected.push_back(std::format("#{}", (2 * i) + 1));
    expected.emplace_back("on");
  }
  expected.push_back(std::format("#{}", 2 * kToggles));
  expected.emplace_back("close");
  EXPECT_EQ(CallsOf(handed), expected);
}

// An ending asks the dump's writer to finish, which writes everything
// recorded and ends the file at the time the ending names, and the wait on it
// returns only once it has. That time is where the simulation let go of its
// output, so no step it recorded is later; one in the same step as the last
// recorded is named once.
TEST(ValueDumpTest, AnEndingReturnsOnceTheFileIsEndedWhereTheRunWas) {
  for (const lyra::SimTime ending_at : {7, 3}) {
    Handed handed;
    const std::unique_ptr<ValueDump> dump = DumpWritingTo(handed);
    // A design with no tops, so the dump declares nothing.
    const Runtime run;
    Scope root;
    dump->Start(DumpSelection{}, root, {}, 0);
    dump->Off(3);
    dump->BeginFinishing(ending_at);
    dump->AwaitFinished();
    std::vector<std::string> expected = {
        "timescale -9", "enddefinitions", "#0", "dumpvars", "#3", "off"};
    if (ending_at > 3) {
      expected.push_back(std::format("#{}", ending_at));
    }
    expected.emplace_back("close");
    EXPECT_EQ(CallsOf(handed), expected) << "ending at " << ending_at;
  }
}

// What the system refused is the failure of whoever asked for the dump, said
// where the simulation next hands the file something -- at the latest where it
// waits on the file -- and said once.
TEST(ValueDumpTest, ARefusalIsRaisedOnceWhereTheSimulationWaits) {
  Handed handed;
  handed.refusing = std::make_error_code(std::errc::no_space_on_device);
  const std::unique_ptr<ValueDump> dump = DumpWritingTo(handed);
  try {
    dump->Off(1);
    dump->Flush();
    FAIL() << "a refusal was not raised";
  } catch (const SimulationError& refused) {
    EXPECT_EQ(
        std::string_view(refused.what()),
        std::format(
            "the dump file 'recorded.vcd' could not be written ({})",
            handed.refusing.message()));
  }
  EXPECT_NO_THROW(dump->Close(2));
}

// A defect the writer meets on its own thread, whatever was thrown, is raised
// once, where the simulation next hands the file something, at the place the
// dump was asked for: that thread runs no statement of the design.
TEST(ValueDumpTest, ADefectOfTheWriterIsRaisedOnceAtThePlaceOfTheDump) {
  struct Breaking {
    std::function<void()> breaking;
    std::string_view invariant;
  };
  const std::array cases{
      Breaking{
          .breaking = [] { throw InternalError("a broken invariant"); },
          .invariant = "a broken invariant"},
      Breaking{
          .breaking = [] { throw std::out_of_range("past the end"); },
          .invariant = "an exception nothing handles (past the end)"},
  };
  for (const auto& [breaking, invariant] : cases) {
    Handed handed;
    handed.breaking = breaking;
    const std::unique_ptr<ValueDump> dump = DumpWritingTo(handed, kWrittenAt);
    try {
      dump->Flush();
      ADD_FAILURE() << "a defect was not raised";
    } catch (const InternalError& broken) {
      EXPECT_EQ(broken.Invariant(), invariant);
      EXPECT_EQ(SourceLocationText(broken.At()), "test.sv:1:1");
    }
    EXPECT_NO_THROW(dump->Close(2));
  }
}

}  // namespace
