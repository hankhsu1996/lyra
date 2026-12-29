// Where a stop is taken, by the thread running the design, against the output
// operations it stands in. Each case stops its own process, so each runs in a
// child and is judged by how that child ended and what it said.

#include "lyra/runtime/signal_watcher.hpp"

#include <csignal>
#include <gtest/gtest.h>
#include <pthread.h>
#include <string_view>
#include <thread>
#include <unistd.h>

#include "lyra/base/write_all.hpp"
#include "lyra/runtime/runtime.hpp"

namespace {

using lyra::runtime::OutputOperation;
using lyra::runtime::Runtime;
using lyra::runtime::SignalWatcher;

void Say(std::string_view text) {
  lyra::base::WriteAsMuchAsTaken(STDERR_FILENO, text);
}

// Waits for whatever ends the process, as the design's thread does once its
// output is cut.
[[noreturn]] void AwaitTheEnd() {
  while (true) {
    ::pause();
  }
}

// A stop arriving while an output operation stands waits for the outermost to
// end, and is then taken: the run says the time it was at and ends by the
// stop's signal. Once taken, every later operation is told the output is cut;
// the run's own thread says where it was meanwhile, in one write, so the
// design's line comes before or after that report, and the process may end
// before it.
TEST(SignalWatcherDeathTest, AStopWaitsForTheOutermostOperation) {
  EXPECT_EXIT(
      {
        Runtime run;
        const SignalWatcher watcher{run};
        {
          const OutputOperation outer;
          {
            const OutputOperation inner;
            ::raise(SIGTERM);
            Say("inside both\n");
          }
          Say("inside the outer\n");
        }
        const OutputOperation later;
        Say(later.OutputCut() ? "cut\n" : "not cut\n");
        AwaitTheEnd();
      },
      testing::KilledBySignal(SIGTERM),
      "^inside both\ninside the outer\n(cut\n)?note: interrupted\nnote: at "
      "time 0ns\n(cut\n)?$");
}

// A stop the system hands to another of the process's threads is taken by the
// thread running the design all the same, between its operations as one
// reaching it directly is.
TEST(SignalWatcherDeathTest, AStopOnAnotherThreadIsTakenByTheDesignsThread) {
  EXPECT_EXIT(
      {
        Runtime run;
        const SignalWatcher watcher{run};
        {
          const OutputOperation standing;
          std::thread([] { ::raise(SIGTERM); }).join();
          Say("standing\n");
        }
        AwaitTheEnd();
      },
      testing::KilledBySignal(SIGTERM),
      "^standing\nnote: interrupted\nnote: at time 0ns\n$");
}

// A second stop ends the process at once, whatever the first is still waiting
// on, and says nothing more.
TEST(SignalWatcherDeathTest, ASecondStopEndsTheProcessAtOnce) {
  EXPECT_EXIT(
      {
        Runtime run;
        const SignalWatcher watcher{run};
        const OutputOperation standing;
        ::raise(SIGINT);
        ::raise(SIGTERM);
        Say("still running\n");
        AwaitTheEnd();
      },
      testing::KilledBySignal(SIGTERM), "^$");
}

// A stop another thread passes on can be lost on its way: `system` (LRM
// 20.17.1) ignores an interrupt while its command runs, which discards one
// waiting to be taken. The run still takes the stop where it ends, rather than
// waiting there for a copy that will never come.
TEST(SignalWatcherDeathTest, AStopWhoseCopyWasLostIsTakenWhereTheRunEnds) {
  EXPECT_EXIT(
      {
        Runtime run;
        {
          const SignalWatcher watcher{run};
          sigset_t stop{};
          ::sigemptyset(&stop);
          ::sigaddset(&stop, SIGTERM);
          ::pthread_sigmask(SIG_BLOCK, &stop, nullptr);
          std::thread([&stop] {
            ::pthread_sigmask(SIG_UNBLOCK, &stop, nullptr);
            ::raise(SIGTERM);
          }).join();
          struct sigaction ignore{};
          ignore.sa_handler = SIG_IGN;
          struct sigaction taking{};
          ::sigaction(SIGTERM, &ignore, &taking);
          ::sigaction(SIGTERM, &taking, nullptr);
          ::pthread_sigmask(SIG_UNBLOCK, &stop, nullptr);
          Say("ending\n");
        }
        Say("past the end\n");
      },
      testing::KilledBySignal(SIGTERM),
      "^ending\nnote: interrupted\nnote: at time 0ns\n$");
}

}  // namespace
