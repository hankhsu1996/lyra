#include "conformance/framework/process.hpp"

#include <algorithm>
#include <array>
#include <cerrno>
#include <charconv>
#include <chrono>
#include <csignal>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <expected>
#include <fcntl.h>
#include <filesystem>
#include <format>
#include <fstream>
#include <iterator>
#include <memory>
#include <mutex>
#include <optional>
#include <poll.h>
#include <ranges>
#include <span>
#include <spawn.h>
#include <string>
#include <string_view>
#include <sys/resource.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <system_error>
#include <thread>
#include <unistd.h>
#include <variant>
#include <vector>

#include "conformance/framework/overloaded.hpp"

namespace conformance::framework {
namespace {

// The end a child that ended reported, or nothing where `status` is neither an
// exit nor a signal.
auto OwnEndOf(int status) -> std::optional<OwnEnd> {
  if (WIFSIGNALED(status)) {
    return Signalled{.signal = WTERMSIG(status)};
  }
  if (WIFEXITED(status)) {
    return Exited{.code = WEXITSTATUS(status)};
  }
  return std::nullopt;
}

auto DecodeWaitStatus(int status) -> ProcessEnd {
  if (const std::optional<OwnEnd> own = OwnEndOf(status)) {
    return AsProcessEnd(*own);
  }
  return CouldNotRun{
      .reason = std::format("waitpid reported status {:#x}", status)};
}

auto WaitPidNoHang(pid_t pid, int* status) -> std::expected<pid_t, int> {
  while (true) {
    pid_t w = waitpid(pid, status, WNOHANG);
    if (w >= 0) {
      return w;
    }
    if (errno == EINTR) {
      continue;
    }
    return std::unexpected(errno);
  }
}

// Waits for a child that was just killed, so it does not linger as a zombie.
// A caller reaching here is already reporting a failure of its own, so neither
// the child's status nor a failure to collect it can change what it reports.
void ReapKilledChild(pid_t pid) {
  int status = 0;
  while (waitpid(pid, &status, 0) < 0 && errno == EINTR) {
  }
}

// How long a child asked to end has to do so, before it is killed. It is
// enough for a program to write a few lines, and it bounds the wait whatever
// the child does.
constexpr std::chrono::seconds kKillDelay{5};

// How long before the test's own end a child still running is out of time: the
// delay it is given once asked, and the time the test takes to report it.
constexpr std::chrono::seconds kReportMargin{15};

// When this process started, near enough: the runner counts a test's time from
// its start, and nothing this process does comes before its statics.
const std::chrono::steady_clock::time_point kStarted =
    std::chrono::steady_clock::now();

// When a child has to be out of the way for the test to report it, where the
// runner states the test's limit (Bazel's TEST_TIMEOUT, in seconds).
auto TestDeadline() -> std::optional<std::chrono::steady_clock::time_point> {
  const char* stated = std::getenv("TEST_TIMEOUT");
  if (stated == nullptr) {
    return std::nullopt;
  }
  const std::string_view text = stated;
  int seconds = 0;
  const char* const last = std::to_address(text.end());
  const auto [end, error] =
      std::from_chars(std::to_address(text.begin()), last, seconds);
  if (error != std::errc{} || end != last) {
    return std::nullopt;
  }
  return kStarted + std::chrono::seconds{seconds} - kReportMargin;
}

auto Earlier(
    std::optional<std::chrono::steady_clock::time_point> a,
    std::optional<std::chrono::steady_clock::time_point> b)
    -> std::optional<std::chrono::steady_clock::time_point> {
  if (a && b) {
    return std::min(*a, *b);
  }
  return a ? a : b;
}

void CloseAll(std::span<struct pollfd> fds) {
  for (auto& fd : fds) {
    if (fd.fd >= 0) {
      close(fd.fd);
      fd.fd = -1;
    }
  }
}

auto ComputePollTimeoutMs(
    std::optional<std::chrono::steady_clock::time_point> deadline) -> int {
  if (!deadline) {
    return 100;
  }
  auto now = std::chrono::steady_clock::now();
  if (now >= *deadline) {
    return 0;
  }
  auto remaining_ms = static_cast<int>(
      std::chrono::duration_cast<std::chrono::milliseconds>(*deadline - now)
          .count());
  return std::min(remaining_ms, 100);
}

// The thread of process `pid` named `name`, the first the system lists, or
// nothing where none is.
auto ThreadNamed(pid_t pid, std::string_view name) -> std::optional<pid_t> {
  std::error_code failed;
  const std::filesystem::path tasks = std::format("/proc/{}/task", pid);
  for (const auto& task : std::filesystem::directory_iterator(tasks, failed)) {
    std::ifstream comm(task.path() / "comm");
    std::string named;
    std::getline(comm, named);
    if (named != name) {
      continue;
    }
    const std::string tid = task.path().filename().string();
    const char* const last = std::to_address(tid.end());
    pid_t parsed = 0;
    const auto [end, error] =
        std::from_chars(std::to_address(tid.begin()), last, parsed);
    if (error == std::errc{} && end == last) {
      return parsed;
    }
  }
  return std::nullopt;
}

// Whether `signal` waits to be taken, as the status file `status` lists it in
// the pending set `field` names: a process's own (`ShdPnd`) or a thread's
// (`SigPnd`). A file that cannot be read, once the child has ended, holds
// nothing pending.
auto Pending(
    const std::filesystem::path& status, std::string_view field, int signal)
    -> bool {
  std::ifstream lines(status);
  for (std::string line; std::getline(lines, line);) {
    const std::size_t digits = line.find_first_not_of(":\t ", field.size());
    if (!line.starts_with(field) || digits == std::string::npos) {
      continue;
    }
    const std::string_view text = std::string_view(line).substr(digits);
    std::uint64_t set = 0;
    std::from_chars(
        std::to_address(text.begin()), std::to_address(text.end()), set, 16);
    return ((set >> (signal - 1)) & 1U) != 0;
  }
  return false;
}

// Asks the child to end as `request` says, answering false where it names a
// thread the child does not have. A signal sent while the last one sent is
// still pending is lost, since the system keeps one of each, so each waits
// until the child has taken the one before, or until `until`, when a
// child that takes none -- one that holds the signal, or stands stopped -- is
// to be killed anyway.
auto AskToEnd(
    pid_t pid, const EndRequest& request,
    std::chrono::steady_clock::time_point until) -> bool {
  std::optional<pid_t> thread;
  if (request.thread) {
    thread = ThreadNamed(pid, *request.thread);
    if (!thread) {
      return false;
    }
  }
  const std::filesystem::path status =
      thread ? std::format("/proc/{}/task/{}/status", pid, *thread)
             : std::format("/proc/{}/status", pid);
  const std::string_view field = thread ? "SigPnd" : "ShdPnd";
  for (int sent = 0; sent < request.times; ++sent) {
    while (Pending(status, field, request.signal) &&
           std::chrono::steady_clock::now() < until) {
      std::this_thread::sleep_for(std::chrono::milliseconds{1});
    }
    if (thread) {
      tgkill(pid, *thread, request.signal);
    } else {
      kill(-pid, request.signal);
    }
  }
  return true;
}

// Asks that no process this one starts leave a core file. A child ended by a
// fault is not over until its core is written, and a host that hands the core
// to a collector -- `systemd-coredump` reads, compresses and stores it -- holds
// the child's end for as long as that takes on a busy machine, so how soon a
// crashing child ends would say as much about the host as about the child.
// LLVM's `not --crash` asks the same before it starts a child it expects to
// crash, and the limit is LLVM's: Linux hands a core to a collector whatever
// the limit, unless the limit is one byte, which no core fits
// (`sys::Process::PreventCoreFiles`).
void PreventCoreFiles() {
  static std::once_flag prevented;
  std::call_once(prevented, [] {
    rlimit limit{};
    if (getrlimit(RLIMIT_CORE, &limit) == 0) {
      limit.rlim_cur = std::min<rlim_t>(1, limit.rlim_max);
      setrlimit(RLIMIT_CORE, &limit);
    }
  });
}

// The environment every child starts in, one `NAME=value` entry each.
auto ChildEnvironment() -> std::vector<std::string> {
  const char* scratch = std::getenv("TEST_TMPDIR");
  const std::optional<std::string> test_home =
      scratch == nullptr || *scratch == '\0'
          ? std::nullopt
          : std::optional<std::string>(scratch);
  std::vector<std::string> environment;
  const auto inherited_entries =
      std::ranges::subrange(environ, std::unreachable_sentinel) |
      std::views::take_while(
          [](const char* entry) { return entry != nullptr; });
  for (const char* entry : inherited_entries) {
    const std::string_view inherited(entry);
    if (!test_home || !inherited.starts_with("HOME=")) {
      environment.emplace_back(inherited);
    }
  }
  if (test_home) {
    environment.push_back("HOME=" + *test_home);
  }
  return environment;
}

auto RunChild(
    const std::filesystem::path& exe, std::span<const std::string> args,
    std::optional<std::chrono::seconds> timeout,
    std::optional<std::string_view> cue,
    const std::optional<std::filesystem::path>& working_directory,
    const EndRequest& request) -> ProcessOutcome {
  PreventCoreFiles();
  // Every end is closed on exec, so a child started at the same moment from
  // another thread inherits none of them: a write end it held would keep this
  // reader waiting for its end of file until that other child exited. The
  // child keeps only the copies made onto its own output.
  std::array<int, 2> stdout_pipe{};
  std::array<int, 2> stderr_pipe{};
  if (pipe2(stdout_pipe.data(), O_CLOEXEC) != 0) {
    return {
        .end = CouldNotRun{.reason = "failed to create stdout pipe"},
        .stdout_text = {},
        .stderr_text = {}};
  }
  if (pipe2(stderr_pipe.data(), O_CLOEXEC) != 0) {
    close(stdout_pipe[0]);
    close(stdout_pipe[1]);
    return {
        .end = CouldNotRun{.reason = "failed to create stderr pipe"},
        .stdout_text = {},
        .stderr_text = {}};
  }

  posix_spawn_file_actions_t actions{};
  posix_spawn_file_actions_init(&actions);
  posix_spawn_file_actions_adddup2(&actions, stdout_pipe[1], STDOUT_FILENO);
  posix_spawn_file_actions_adddup2(&actions, stderr_pipe[1], STDERR_FILENO);
  if (working_directory) {
    posix_spawn_file_actions_addchdir_np(&actions, working_directory->c_str());
  }

  std::string exe_str = exe.string();
  std::vector<char*> argv;
  argv.reserve(args.size() + 2);
  argv.push_back(exe_str.data());
  std::vector<std::string> arg_copies(args.begin(), args.end());
  for (auto& arg : arg_copies) {
    argv.push_back(arg.data());
  }
  argv.push_back(nullptr);
  std::vector<std::string> environment = ChildEnvironment();
  std::vector<char*> envp;
  envp.reserve(environment.size() + 1);
  for (auto& entry : environment) {
    envp.push_back(entry.data());
  }
  envp.push_back(nullptr);

  // The child leads a process group of its own, so that ending it ends what it
  // started too: a descendant left running holds the pipes open, and the wait
  // for them would last as long as the descendant does.
  posix_spawnattr_t attributes{};
  posix_spawnattr_init(&attributes);
  posix_spawnattr_setflags(&attributes, POSIX_SPAWN_SETPGROUP);
  posix_spawnattr_setpgroup(&attributes, 0);

  pid_t pid = 0;
  int spawn_result = posix_spawn(
      &pid, exe_str.c_str(), &actions, &attributes, argv.data(), envp.data());
  posix_spawnattr_destroy(&attributes);
  posix_spawn_file_actions_destroy(&actions);

  close(stdout_pipe[1]);
  close(stderr_pipe[1]);

  if (spawn_result != 0) {
    close(stdout_pipe[0]);
    close(stderr_pipe[0]);
    return {
        .end =
            CouldNotRun{
                .reason = std::format(
                    "posix_spawn failed: {}", std::strerror(spawn_result))},
        .stdout_text = {},
        .stderr_text = {}};
  }

  ProcessOutcome outcome;
  int status = 0;
  bool child_reaped = false;
  bool killed = false;
  // What the caller ends the child on -- its time, or its cue -- and the
  // test's own end are kept apart, because only the first says anything about
  // the child. A child that reaches either is asked to end, then killed if it
  // has not once the delay is over, as `timeout -k` and Bazel's own test
  // runner do.
  std::optional<std::chrono::steady_clock::time_point> own_deadline;
  if (timeout) {
    own_deadline = std::chrono::steady_clock::now() + *timeout;
  }
  std::optional<std::chrono::steady_clock::time_point> deadline =
      Earlier(own_deadline, TestDeadline());
  std::optional<ProcessEnd> asked_to_end;

  std::array<struct pollfd, 2> fds{};
  fds[0] = {.fd = stdout_pipe[0], .events = POLLIN, .revents = 0};
  fds[1] = {.fd = stderr_pipe[0], .events = POLLIN, .revents = 0};
  int open_fds = 2;
  const int stdout_fd = stdout_pipe[0];

  std::array<char, 4096> buffer{};

  while (open_fds > 0 || !child_reaped) {
    const int poll_timeout_ms = ComputePollTimeoutMs(deadline);
    const int ready = poll(fds.data(), fds.size(), poll_timeout_ms);
    if (ready < 0 && errno != EINTR) {
      kill(-pid, SIGKILL);
      ReapKilledChild(pid);
      outcome.end = CouldNotRun{
          .reason = std::format("poll failed: {}", std::strerror(errno))};
      CloseAll(fds);
      return outcome;
    }

    for (auto& fd : fds) {
      if (fd.fd >= 0 && (fd.revents & (POLLIN | POLLHUP)) != 0) {
        ssize_t n = read(fd.fd, buffer.data(), buffer.size());
        if (n > 0) {
          auto& target =
              (fd.fd == stdout_fd) ? outcome.stdout_text : outcome.stderr_text;
          target.append(buffer.data(), static_cast<size_t>(n));
        } else {
          close(fd.fd);
          fd.fd = -1;
          --open_fds;
        }
      }
    }

    if (!child_reaped) {
      auto wait_result = WaitPidNoHang(pid, &status);
      if (!wait_result) {
        outcome.end = CouldNotRun{
            .reason = std::format(
                "waitpid failed: {}", std::strerror(wait_result.error()))};
        CloseAll(fds);
        return outcome;
      }
      if (*wait_result == pid) {
        child_reaped = true;
      }
    }

    const auto now = std::chrono::steady_clock::now();
    // A child that wrote its cue and then ended by itself was not ended by its
    // caller, so the cue counts only while the child runs.
    const bool cue_written = !asked_to_end && !child_reaped && cue &&
                             outcome.stderr_text.contains(*cue);
    if (cue_written || (deadline && now >= *deadline)) {
      if (!asked_to_end) {
        if (!cue_written) {
          kill(-pid, SIGTERM);
          asked_to_end = own_deadline && now >= *own_deadline
                             ? ProcessEnd{TimedOut{}}
                             : ProcessEnd{TestTimedOut{}};
        } else if (AskToEnd(pid, request, now + kKillDelay)) {
          asked_to_end = StoppedOnCue{};
        } else {
          kill(-pid, SIGKILL);
          ReapKilledChild(pid);
          outcome.end = CouldNotRun{
              .reason = std::format(
                  "the child has no thread named '{}'", *request.thread)};
          CloseAll(fds);
          return outcome;
        }
        deadline = now + kKillDelay;
      } else {
        kill(-pid, SIGKILL);
        if (!child_reaped) {
          ReapKilledChild(pid);
          child_reaped = true;
          killed = true;
        }
        deadline.reset();
      }
    }
  }

  if (!asked_to_end) {
    outcome.end = DecodeWaitStatus(status);
    return outcome;
  }
  if (auto* stopped = std::get_if<StoppedOnCue>(&*asked_to_end);
      stopped != nullptr && !killed) {
    stopped->ended = OwnEndOf(status);
  }
  outcome.end = *asked_to_end;
  return outcome;
}

}  // namespace

auto ChildEnvironmentValue(std::string_view name)
    -> std::optional<std::string> {
  const std::string prefix = std::format("{}=", name);
  for (const std::string& entry : ChildEnvironment()) {
    if (entry.starts_with(prefix)) {
      return entry.substr(prefix.size());
    }
  }
  return std::nullopt;
}

auto RunChildProcess(
    const std::filesystem::path& exe, std::span<const std::string> args,
    std::optional<std::chrono::seconds> timeout,
    const std::optional<std::filesystem::path>& working_directory)
    -> ProcessOutcome {
  return RunChild(exe, args, timeout, std::nullopt, working_directory, {});
}

auto RunChildProcessUntilItWrites(
    const std::filesystem::path& exe, std::span<const std::string> args,
    std::string_view cue,
    const std::optional<std::filesystem::path>& working_directory,
    const EndRequest& request) -> ProcessOutcome {
  return RunChild(exe, args, std::nullopt, cue, working_directory, request);
}

auto RunShellScript(
    std::string_view script, std::span<const std::string> positional,
    std::optional<std::chrono::seconds> timeout,
    const std::optional<std::filesystem::path>& working_directory)
    -> ProcessOutcome {
  const std::optional<std::filesystem::path> sh = FindOnPath("sh");
  if (!sh) {
    return {
        .end = CouldNotRun{.reason = "no 'sh' on PATH"},
        .stdout_text = {},
        .stderr_text = {}};
  }
  std::vector<std::string> shell_args = {"-c", std::string{script}};
  shell_args.insert(shell_args.end(), positional.begin(), positional.end());
  return RunChildProcess(*sh, shell_args, timeout, working_directory);
}

auto RunUnderAddressLimit(
    const std::filesystem::path& program, std::span<const std::string> args,
    int kibibytes,
    const std::optional<std::filesystem::path>& working_directory)
    -> ProcessOutcome {
  std::vector<std::string> positional = {program.string()};
  positional.insert(positional.end(), args.begin(), args.end());
  return RunShellScript(
      std::format(R"(ulimit -v {} && exec "$0" "$@")", kibibytes), positional,
      std::nullopt, working_directory);
}

auto FindOnPath(std::string_view name) -> std::optional<std::filesystem::path> {
  const char* path = std::getenv("PATH");
  std::string_view rest = path == nullptr ? "" : path;
  while (!rest.empty()) {
    const std::size_t colon = rest.find(':');
    const std::filesystem::path candidate =
        std::filesystem::path(rest.substr(0, colon)) / name;
    if (std::filesystem::exists(candidate)) {
      return candidate;
    }
    rest.remove_prefix(
        colon == std::string_view::npos ? rest.size() : colon + 1);
  }
  return std::nullopt;
}

auto ResolveCallerPath(std::string_view written) -> std::filesystem::path {
  const std::filesystem::path path(written);
  if (path.is_absolute()) {
    return path.lexically_normal();
  }
  const char* started_in = std::getenv("BUILD_WORKING_DIRECTORY");
  if (started_in != nullptr && *started_in != '\0') {
    return (std::filesystem::path(started_in) / path).lexically_normal();
  }
  return std::filesystem::absolute(path).lexically_normal();
}

auto TimeLeft(std::optional<std::chrono::steady_clock::time_point> deadline)
    -> std::optional<std::chrono::seconds> {
  if (!deadline) {
    return std::nullopt;
  }
  const auto left = std::chrono::ceil<std::chrono::seconds>(
      *deadline - std::chrono::steady_clock::now());
  return std::max(left, std::chrono::seconds::zero());
}

auto VersionOf(const std::filesystem::path& program)
    -> std::optional<std::string> {
  const std::vector<std::string> ask{"--version"};
  const ProcessOutcome answer =
      RunChildProcess(program, ask, kQuestionAnsweredWithin);
  const std::string_view text = answer.stdout_text;
  const std::string_view first = text.substr(0, text.find('\n'));
  if (ExitCodeOf(answer) != 0 || first.empty()) {
    return std::nullopt;
  }
  return std::string(first);
}

auto MakeScratchDir() -> std::expected<std::filesystem::path, std::string> {
  std::error_code no_temporary;
  const std::filesystem::path temporary =
      std::filesystem::temp_directory_path(no_temporary);
  if (no_temporary) {
    return std::unexpected(
        std::format(
            "no directory for temporary files: {}", no_temporary.message()));
  }
  const auto base = temporary / "conformance-XXXXXX";
  std::string templ = base.string();
  if (mkdtemp(templ.data()) == nullptr) {
    return std::unexpected(
        std::format(
            "mkdtemp('{}') failed: {}", base.string(), std::strerror(errno)));
  }
  return std::filesystem::path(templ);
}

auto AsProcessEnd(const OwnEnd& end) -> ProcessEnd {
  return std::visit([](const auto& own) -> ProcessEnd { return own; }, end);
}

auto ExitCodeOf(const ProcessOutcome& outcome) -> std::optional<int> {
  if (const auto* exited = std::get_if<Exited>(&outcome.end)) {
    return exited->code;
  }
  return std::nullopt;
}

auto Describe(const ProcessEnd& end) -> std::string {
  return std::visit(
      Overloaded{
          [](const CouldNotRun& failed) {
            return std::format("could not be run: {}", failed.reason);
          },
          [](const Exited& exited) {
            return std::format("exited with {}", exited.code);
          },
          [](const Signalled& signalled) {
            return std::format("ended by signal {}", signalled.signal);
          },
          [](const TimedOut&) { return std::string{"ran out of its time"}; },
          [](const StoppedOnCue& stopped) {
            return stopped.ended
                       ? std::format(
                             "was asked to end once it wrote what was "
                             "awaited, and {}",
                             Describe(AsProcessEnd(*stopped.ended)))
                       : std::string{
                             "was asked to end once it wrote what was "
                             "awaited, did not, and was killed"};
          },
          [](const TestTimedOut&) {
            return std::string{"was ended because its test ran out of time"};
          },
      },
      end);
}

auto Transcript(const Step& step) -> std::string {
  std::string command = step.program.string();
  for (const std::string& arg : step.arguments) {
    command += ' ';
    command += arg;
  }
  return std::format(
      "$ {}\n{}\nstdout:\n{}\nstderr:\n{}\n", command,
      Describe(step.outcome.end), step.outcome.stdout_text,
      step.outcome.stderr_text);
}

}  // namespace conformance::framework
