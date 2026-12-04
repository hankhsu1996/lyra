#pragma once

#include <chrono>
#include <csignal>
#include <expected>
#include <filesystem>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

namespace conformance::framework {

// The child was never seen to end: it could not be started, or this process
// lost track of it. Neither says anything about the program it named.
struct CouldNotRun {
  std::string reason;
};

struct Exited {
  int code = 0;
};

struct Signalled {
  int signal = 0;
};

// The end a child came to by itself.
using OwnEnd = std::variant<Exited, Signalled>;

// The child was still running when the time its caller gave it was up, and
// was ended for it.
struct TimedOut {};

// The child wrote what its caller was waiting for, and was then asked to end.
struct StoppedOnCue {
  // How it ended once asked, or nothing where it had not ended once the delay
  // it is given had passed, and was killed.
  std::optional<OwnEnd> ended;
};

// The child was still running when the test running it was about to run out of
// time, and was ended so the test could report it. It says nothing of the
// child, only that the test had no time left to wait.
struct TestTimedOut {};

// How a child ended. An exit code exists only where the child exited, so a
// child a signal, a time limit or its caller ended can never read as one that
// succeeded. Nothing having been run comes first, so a value nobody filled in
// is not a success either.
using ProcessEnd = std::variant<
    CouldNotRun, Exited, Signalled, TimedOut, StoppedOnCue, TestTimedOut>;

struct ProcessOutcome {
  ProcessEnd end;
  std::string stdout_text;
  std::string stderr_text;
};

// One command that was run, as someone running it again needs it: what was run,
// where, how it ended, and both streams.
struct Step {
  std::filesystem::path program;
  std::vector<std::string> arguments;
  std::filesystem::path directory;
  ProcessOutcome outcome;
};

// The end a child came to by itself, among every end a child may come to.
auto AsProcessEnd(const OwnEnd& end) -> ProcessEnd;

// The code the child exited with, where it exited at all.
auto ExitCodeOf(const ProcessOutcome& outcome) -> std::optional<int>;

// How the child ended, in words: "exited with 3", "ended by signal 9".
auto Describe(const ProcessEnd& end) -> std::string;

// A command and everything it did: what was run, how it ended, and both
// streams, as a reader who was not there needs them.
auto Transcript(const Step& step) -> std::string;

// The program of that name as the shell that started this would find it, or
// nothing where no directory on PATH holds one.
auto FindOnPath(std::string_view name) -> std::optional<std::filesystem::path>;

// The value `name` has in the environment every child this process starts runs
// in, or nothing where it has none there.
auto ChildEnvironmentValue(std::string_view name) -> std::optional<std::string>;

// A path written on this program's command line, as its caller meant it.
// `bazel run` starts a program inside its runfiles and says where it was
// started from, so a relative path is taken from there rather than from where
// the program runs.
auto ResolveCallerPath(std::string_view written) -> std::filesystem::path;

// How long a child started now may run to end by `deadline`: nothing where
// there is no deadline, and none at all where it has passed.
auto TimeLeft(std::optional<std::chrono::steady_clock::time_point> deadline)
    -> std::optional<std::chrono::seconds>;

// How long a program may take to answer a question about itself -- its
// version, where it is installed -- which it does at once. It guards against
// one that never answers, so a run does not wait on it before any case.
inline constexpr std::chrono::seconds kQuestionAnsweredWithin{30};

// The first line `program --version` prints, which is where a command-line
// tool says what release it is, or nothing where it says nothing, fails, or
// does not answer in time.
auto VersionOf(const std::filesystem::path& program)
    -> std::optional<std::string>;

// A directory of the caller's own to run in. The name is drawn rather than
// derived from anything, because a run that repeats must not inherit what an
// earlier one left. Returns why it failed rather than throwing, so a setup
// failure is reported as the run failing rather than as a crash.
auto MakeScratchDir() -> std::expected<std::filesystem::path, std::string>;

// Spawns `exe` with `args` and collects both streams. It starts in
// `working_directory` where one is given, and where this process is otherwise.
//
// It runs in this process's environment, except that under a test runner,
// which names a scratch directory for each test, its home is that directory: a
// program a user starts keeps what it builds in their home, and one a test
// starts keeps it in a home of the test's own, never in one another test
// shares. Bazel leaves a test's home unexported, so without this a child would
// run with no home at all.
//
// A child is out of time shortly before the test running it would be ended for
// its own time: the child is ended first, so the test reports which child it
// was and what it wrote rather than only that the test's time passed. A caller
// gives a `timeout` of its own only so that one child that never ends does not
// hold up what is run after it or beside it. Outside a test runner that states
// a limit, a child given no `timeout` has none.
//
// A child out of time is asked to end and killed if it has not shortly after,
// and is reported by whose time ran out whatever it does once asked, an exit
// of 0 included. What it writes when asked is kept as evidence: a program Lyra
// built says the simulation time its run had reached, which only the program
// knows.
auto RunChildProcess(
    const std::filesystem::path& exe, std::span<const std::string> args,
    std::optional<std::chrono::seconds> timeout = std::nullopt,
    const std::optional<std::filesystem::path>& working_directory =
        std::nullopt) -> ProcessOutcome;

// How a child is asked to end once it writes its cue.
struct EndRequest {
  // SIGTERM as a runner asks, SIGINT as a terminal's interrupt key does.
  int signal = SIGTERM;
  // Sent to the child's process group, as a terminal sends it, and so to
  // whichever of the child's threads the system picks; or, where this names
  // one, to the child's first thread of that name alone. A program that takes
  // a request on whichever thread it lands is tested by landing it on one
  // that is not the thread it started on.
  std::optional<std::string_view> thread;
  // How many times it is sent, one straight after another, as someone does
  // who will not wait for the first.
  int times = 1;
};

// Runs `exe` as `RunChildProcess` does, and asks it to end as `request` says
// once its standard error holds `cue`, as `expect` waits on what a child
// writes before signalling it; a child that has not ended once the delay is
// over is killed. A test stopping a run from outside stops it where the run
// says it has got to, which no time limit can promise on a busy machine. The
// cue is read from standard error so that writing it hands over nothing the
// child holds of its standard output. A child that never writes the cue is
// ended where its test would otherwise run out of time, and one with no
// thread of the name the request gives could not be run as asked.
auto RunChildProcessUntilItWrites(
    const std::filesystem::path& exe, std::span<const std::string> args,
    std::string_view cue,
    const std::optional<std::filesystem::path>& working_directory =
        std::nullopt,
    const EndRequest& request = {}) -> ProcessOutcome;

// Runs `script` in a shell, which reads `positional` as its own `$0`, `$1` and
// on, so none of them is read as shell text, in `working_directory` where one
// is given. A machine with no shell answers that the script could not be run.
auto RunShellScript(
    std::string_view script, std::span<const std::string> positional = {},
    std::optional<std::chrono::seconds> timeout = std::nullopt,
    const std::optional<std::filesystem::path>& working_directory =
        std::nullopt) -> ProcessOutcome;

// Runs `program` with `args` in a shell that has first limited its own address
// space to `kibibytes`, so a program that asks for more is refused by its host,
// in `working_directory` where one is given.
auto RunUnderAddressLimit(
    const std::filesystem::path& program, std::span<const std::string> args,
    int kibibytes,
    const std::optional<std::filesystem::path>& working_directory =
        std::nullopt) -> ProcessOutcome;

}  // namespace conformance::framework
