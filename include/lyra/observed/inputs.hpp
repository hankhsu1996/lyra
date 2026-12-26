#pragma once

#include <expected>
#include <filesystem>
#include <map>
#include <mutex>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <variant>
#include <vector>

#include <slang/text/Glob.h>
#include <slang/util/OS.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/statistics/statistics.hpp"

namespace lyra::observed {

// What a build asks of what lies outside it, each question in the form the
// next build asks it again, as BuildXL's observed path set holds each access a
// tool made. The first four are the questions the front end asks, which it
// reports where it asks them; the rest are Lyra's own.

// The bytes of the file at `path`, or why there are none.
struct FileContentRead {
  std::filesystem::path path;
};

// The path `path` names once every symbolic link and `..` it reaches is
// resolved, or why it cannot be.
struct PathResolution {
  std::filesystem::path path;
};

// The paths `pattern` matches from `base`, of the kind `mode` looks for, with
// environment references in the pattern expanded where `expand_variables`.
struct PatternExpansion {
  std::filesystem::path base;
  std::string pattern;
  slang::GlobMode mode;
  bool expand_variables;
};

// The value of the environment variable `name`, or that it is not set.
struct EnvironmentRead {
  std::string name;
};

// What kind of file lies at `path`, following symbolic links, or that none
// does.
struct PathProbe {
  std::filesystem::path path;
};

// The name and kind of every entry of the directory at `path`.
struct DirectoryEnumeration {
  std::filesystem::path path;
};

// Which file the program at `path` is, when it last changed, how large it is,
// and the build id its linker gave it: the identity a build takes a program by
// without reading it whole.
struct ExecutableIdentity {
  std::filesystem::path path;
};

// Which file the program named `name` is, as a shell finds a command: the
// file itself where the name has a directory in it, and otherwise the first
// directory on PATH holding one.
struct ProgramByName {
  std::string name;
};

using Input = std::variant<
    FileContentRead, PathResolution, PatternExpansion, EnvironmentRead,
    PathProbe, DirectoryEnumeration, ExecutableIdentity, ProgramByName>;

// One question a build asked and the answer it got, each as the bytes two of
// them are compared by.
struct ObservedInput {
  std::string input;
  std::string answer;
};

// The bytes `input` is compared and kept by, and the question they hold;
// nothing where the bytes hold none.
auto EncodeInput(const Input& input) -> std::string;
auto DecodeInput(std::string_view bytes) -> std::optional<Input>;

// The answer `input` gets now, in the form an observed input keeps it.
auto AnswerNow(const Input& input) -> std::string;

// The question `input` holds, in the words a person reading why a build
// compiled again reads it.
auto Describe(const Input& input) -> std::string;

// The inputs a build observed, as the store keeps them, and read back; bytes
// that do not read back whole hold none.
auto EncodeObservedInputs(const std::vector<ObservedInput>& inputs)
    -> std::string;
auto DecodeObservedInputs(std::string_view bytes)
    -> std::optional<std::vector<ObservedInput>>;

// Every question one invocation asked of what lies outside it and the answer
// each got, recorded where each is asked, from any thread, from before its
// command line is read: a command file the line names, and each variable it
// expands, are inputs too.
class Inputs {
 public:
  void Record(const Input& input, std::string answer);

  // Every question asked so far and its one answer, in the order of their
  // bytes, leaving out what the invocation itself writes, which is no input: a
  // question about a path that is or lies under one of `own_outputs`, as a
  // build tool leaves an action's declared outputs out of what it read. Where
  // another question got two answers -- a file edited while the build read it,
  // as ccache counts an input file modified during compilation -- the build
  // observed no one set of inputs, and the first such question is the answer
  // instead, in the reason the statistics give for storing nothing, as
  // ccache's check returns the counter it bumps.
  [[nodiscard]] auto Settled(
      std::span<const std::filesystem::path> own_outputs) const
      -> std::expected<std::vector<ObservedInput>, statistics::InputModified>;

  // The answer this invocation got to the question `input` holds, where it
  // asked it.
  [[nodiscard]] auto AnswerOf(const std::string& input) const
      -> std::optional<std::string>;

 private:
  // A question kept as it was asked beside the bytes it is keyed by, so
  // settling the inputs reads what each question is about without decoding.
  struct Answered {
    Input input;
    std::string answer;
  };

  mutable std::mutex mutex_;
  std::map<std::string, Answered> answers_;
  std::set<std::string> contradicted_;
};

// Records into `inputs` every question asked of what lies outside the build
// while it lives: the front end's, which it reports itself, and Lyra's own,
// asked through the functions below. One capture at a time, since the front
// end reports to one listener.
class Capture {
 public:
  explicit Capture(Inputs& inputs);
  Capture(const Capture&) = delete;
  auto operator=(const Capture&) -> Capture& = delete;
  Capture(Capture&&) = delete;
  auto operator=(Capture&&) -> Capture& = delete;
  ~Capture();

 private:
  decltype(slang::OS::captureInputs({})) front_end_;
};

// Whether every question an earlier build asked still gets the answer it got
// then, each asked of the outside world once however many sets of observed
// inputs hold it: the answer the build in force already got where it asked the
// same question, and otherwise the answer now, asked outside any capture, since
// checking an earlier build's inputs is no read of this one.
class CurrentAnswers {
 public:
  explicit CurrentAnswers(const Inputs& asked);

  // Why the set of observed inputs kept as `kept` does not hold now, in the
  // reason the statistics give for the miss: the first question in it that
  // answers otherwise, in the words a person reads it in, or a damaged entry,
  // where its bytes do not read back as a set or hold a question this build
  // cannot ask again. Nothing where every question in it answers as it did.
  auto MismatchOf(std::string_view kept)
      -> std::optional<statistics::MissReason>;

 private:
  const Inputs* asked_;
  std::map<std::string, std::string> answered_;
};

// Lyra's own questions, each asked now and recorded into the capture in force
// where there is one.

// The bytes of `path`, or why there are none.
auto ReadFile(const std::filesystem::path& path)
    -> std::expected<std::string, base::DiagMessage>;

// Whether a file of any kind lies at `path`, as `std::filesystem::exists`
// answers it.
auto Exists(const std::filesystem::path& path) -> bool;

// The path `path` resolves to, or why it does not.
auto Resolve(const std::filesystem::path& path, std::error_code& ec)
    -> std::filesystem::path;

// The file `path` names, as the one path it resolves to with its links
// followed, or `path` itself where it does not resolve, so two spellings of one
// file give one answer.
auto Canonical(const std::filesystem::path& path) -> std::filesystem::path;

// The entries of the directory at `path`, sorted by name, and in `ec` why it
// could not be read whole.
auto Enumerate(const std::filesystem::path& path, std::error_code& ec)
    -> std::vector<std::filesystem::directory_entry>;

// Every regular file under the directory `dir`, a link followed to what it
// names, sorted; and in `ec` why a directory under it could not be read.
auto FilesUnder(const std::filesystem::path& dir, std::error_code& ec)
    -> std::vector<std::filesystem::path>;

// The file the program named `name` is, or why there is none.
auto FindProgramByName(std::string_view name)
    -> std::expected<std::filesystem::path, base::DiagMessage>;

// The digest of the bytes of `path`, read once whatever their size; nothing
// where it cannot be read.
auto DigestFile(const std::filesystem::path& path)
    -> std::optional<stable_hash::Fingerprint>;

// The value the environment variable `name` has, where it is set.
auto ReadVariable(const char* name) -> std::optional<std::string>;

// The identity of the program at `path`, as the text an action names it by.
auto IdentifyExecutable(const std::filesystem::path& path) -> std::string;

}  // namespace lyra::observed
