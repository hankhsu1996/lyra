#include "lyra/observed/inputs.hpp"

#include <algorithm>
#include <atomic>
#include <cstdint>
#include <cstdlib>
#include <expected>
#include <filesystem>
#include <format>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <unistd.h>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/ADT/StringExtras.h>
#include <llvm/Object/BuildID.h>
#include <llvm/Object/ObjectFile.h>
#include <llvm/Support/Error.h>
#include <llvm/Support/MemoryBuffer.h>
#include <slang/text/Glob.h>
#include <slang/util/OS.h>
#include <slang/util/SmallVector.h>

#include "lyra/base/codec.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/paths/within.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/statistics/statistics.hpp"

namespace lyra::observed {

namespace {

// The build whose questions are being recorded, where one is. The front end
// reports from whichever thread reads, so every thread reaches the one record.
auto Capturing() -> std::atomic<Inputs*>& {
  static std::atomic<Inputs*> capturing{nullptr};
  return capturing;
}

// Whether this thread is checking an earlier build's questions, whose answers
// are no read of the build in force.
auto CheckingEarlierInputs() -> bool& {
  thread_local bool checking = false;
  return checking;
}

auto InForce() -> Inputs* {
  if (CheckingEarlierInputs()) {
    return nullptr;
  }
  return Capturing().load(std::memory_order_acquire);
}

// Records `input` and its answer into the capture in force, where there is
// one.
void Observe(const Input& input, std::string answer) {
  if (Inputs* in_force = InForce()) {
    in_force->Record(input, std::move(answer));
  }
}

auto ErrorAnswer(std::error_code error) -> std::string {
  return std::format("error {}", error.value());
}

auto DigestAnswer(const stable_hash::Fingerprint& digest) -> std::string {
  return "bytes " + stable_hash::HexOf(digest);
}

auto FileContentAnswer(std::error_code error, std::string_view contents)
    -> std::string {
  if (error) {
    return ErrorAnswer(error);
  }
  return DigestAnswer(stable_hash::FingerprintOfText(contents));
}

auto ResolutionAnswer(
    const std::filesystem::path& resolved, std::error_code error)
    -> std::string {
  if (error) {
    return ErrorAnswer(error);
  }
  return "path " + resolved.string();
}

auto ExpansionAnswer(
    std::span<const std::filesystem::path> matches, std::error_code error)
    -> std::string {
  std::string answer = std::format("matches {}\n", matches.size());
  for (const std::filesystem::path& match : matches) {
    answer += match.string();
    answer += '\n';
  }
  if (error) {
    answer += ErrorAnswer(error);
  }
  return answer;
}

auto VariableAnswer(const std::optional<std::string_view>& value)
    -> std::string {
  if (!value.has_value()) {
    return "unset";
  }
  return std::format("set {}", *value);
}

auto ValueOf(const char* variable) -> std::optional<std::string> {
  const char* const value = std::getenv(variable);
  return value == nullptr ? std::nullopt : std::optional<std::string>(value);
}

auto ProbeAnswer(std::filesystem::file_type kind) -> std::string {
  return std::format("kind {}", static_cast<int>(kind));
}

auto SearchAnswer(
    const std::expected<std::filesystem::path, base::DiagMessage>& found)
    -> std::string {
  if (!found) {
    return "none";
  }
  return "found " + found->string();
}

// The entries of `dir` with their kinds, sorted, and the answer they make; `ec`
// says why the directory could not be read whole.
auto EnumerateDirectory(const std::filesystem::path& dir, std::error_code& ec)
    -> std::pair<std::vector<std::filesystem::directory_entry>, std::string> {
  std::vector<std::filesystem::directory_entry> entries;
  ec.clear();
  for (std::filesystem::directory_iterator it(dir, ec), end; !ec && it != end;
       it.increment(ec)) {
    entries.push_back(*it);
  }
  std::ranges::sort(entries, {}, &std::filesystem::directory_entry::path);
  if (ec) {
    return {std::move(entries), ErrorAnswer(ec)};
  }
  std::string answer = std::format("entries {}\n", entries.size());
  for (const std::filesystem::directory_entry& entry : entries) {
    std::error_code kind_ec;
    answer += std::format(
        "{}\t{}\n", entry.path().filename().string(),
        static_cast<int>(entry.status(kind_ec).type()));
  }
  return {std::move(entries), std::move(answer)};
}

// What reading `path` whole gives: its bytes, or why there are none.
struct ReadBytes {
  std::error_code error;
  std::unique_ptr<llvm::MemoryBuffer> bytes;

  [[nodiscard]] auto Contents() const -> std::string_view {
    if (bytes == nullptr) {
      return {};
    }
    return {bytes->getBufferStart(), bytes->getBufferSize()};
  }
};

auto ReadWhole(const std::filesystem::path& path) -> ReadBytes {
  constexpr bool kAsText = false;
  constexpr bool kNullTerminated = false;
  auto buffer =
      llvm::MemoryBuffer::getFile(path.string(), kAsText, kNullTerminated);
  if (!buffer) {
    return ReadBytes{.error = buffer.getError(), .bytes = nullptr};
  }
  return ReadBytes{.error = {}, .bytes = std::move(*buffer)};
}

auto IsExecutableFile(const std::filesystem::path& path) -> bool {
  std::error_code ec;
  if (!std::filesystem::is_regular_file(path, ec) || ec) {
    return false;
  }
  return access(path.c_str(), X_OK) == 0;
}

auto Search(std::string_view name)
    -> std::expected<std::filesystem::path, base::DiagMessage> {
  const std::filesystem::path candidate(name);
  if (candidate.is_absolute() || candidate.has_parent_path()) {
    auto absolute = std::filesystem::absolute(candidate);
    if (IsExecutableFile(absolute)) {
      return absolute;
    }
    return std::unexpected(
        base::DiagMessage("'{}' is not an executable file", absolute.string()));
  }
  const char* path_env = std::getenv("PATH");
  if (path_env == nullptr) {
    return std::unexpected(
        base::DiagMessage(
            "PATH is not set, so '{}' cannot be found", candidate.string()));
  }
  std::string_view path(path_env);
  while (!path.empty()) {
    const auto sep = path.find(':');
    const auto entry = path.substr(0, sep);
    if (!entry.empty()) {
      // Whole, since whoever is told of the program may run it elsewhere.
      auto full =
          std::filesystem::absolute(std::filesystem::path(entry) / candidate);
      if (IsExecutableFile(full)) {
        return full;
      }
    }
    if (sep == std::string_view::npos) {
      break;
    }
    path.remove_prefix(sep + 1);
  }
  return std::unexpected(
      base::DiagMessage("'{}' is not on PATH", candidate.string()));
}

// The build id the program at `path` carries, in hexadecimal, or nothing where
// it carries none: a script, or a program linked without one.
auto BuildIdOf(const std::filesystem::path& path) -> std::string {
  const ReadBytes whole = ReadWhole(path);
  if (whole.error) {
    return {};
  }
  auto object = llvm::object::ObjectFile::createObjectFile(
      whole.bytes->getMemBufferRef());
  if (!object) {
    llvm::consumeError(object.takeError());
    return {};
  }
  return llvm::toHex(llvm::object::getBuildID(object->get()));
}

// Which program lies at `path`: the file it resolves to, when that file last
// changed, how large it is, and its build id, which tells apart two versions a
// package gave one date. The build id is read once for each file so named,
// since a build asks this of its compiler for every action.
auto IdentityOf(const std::filesystem::path& path) -> std::string {
  std::error_code resolve_ec;
  const std::filesystem::path resolved =
      std::filesystem::canonical(path, resolve_ec);
  // A file that cannot be read answers the same sentinel every time, so it
  // names consistently rather than failing a build that may not need it.
  std::error_code read_ec;
  const std::filesystem::directory_entry file(
      resolve_ec ? path : resolved, read_ec);
  const std::string found = std::format(
      "{}\n{}\n{}", file.path().string(),
      file.last_write_time(read_ec).time_since_epoch().count(),
      file.file_size(read_ec));
  static std::mutex mutex;
  static std::map<std::string, std::string> build_ids;
  const std::scoped_lock lock(mutex);
  const auto [at, first] = build_ids.try_emplace(found);
  if (first) {
    at->second = BuildIdOf(file.path());
  }
  return std::format("{}\n{}", found, at->second);
}

// The path a question is about, for telling a question about the build's own
// output from one about its inputs.
auto PathOf(const Input& input) -> std::optional<std::filesystem::path> {
  return std::visit(
      Overloaded{
          [](const PatternExpansion& expansion)
              -> std::optional<std::filesystem::path> {
            return expansion.base;
          },
          [](const EnvironmentRead&) -> std::optional<std::filesystem::path> {
            return std::nullopt;
          },
          [](const ProgramByName&) -> std::optional<std::filesystem::path> {
            return std::nullopt;
          },
          [](const FileContentRead& file)
              -> std::optional<std::filesystem::path> { return file.path; },
          [](const PathResolution& resolution)
              -> std::optional<std::filesystem::path> {
            return resolution.path;
          },
          [](const PathProbe& probe) -> std::optional<std::filesystem::path> {
            return probe.path;
          },
          [](const DirectoryEnumeration& directory)
              -> std::optional<std::filesystem::path> {
            return directory.path;
          },
          [](const ExecutableIdentity& program)
              -> std::optional<std::filesystem::path> { return program.path; }},
      input);
}

// The front end's report of a read, as the question and answer Lyra records.
void RecordFrontEndRead(Inputs& inputs, const slang::OS::ObservedInput& read) {
  std::visit(
      Overloaded{
          [&](const slang::OS::FileContentRead& file) {
            inputs.Record(
                FileContentRead{.path = file.path},
                FileContentAnswer(file.error, file.contents));
          },
          [&](const slang::OS::PathResolution& resolution) {
            inputs.Record(
                PathResolution{.path = resolution.requested},
                ResolutionAnswer(resolution.resolved, resolution.error));
          },
          [&](const slang::OS::PatternExpansion& expansion) {
            inputs.Record(
                PatternExpansion{
                    .base = expansion.basePath,
                    .pattern = std::string(expansion.pattern),
                    .mode = expansion.mode,
                    .expand_variables = expansion.expandEnvVars},
                ExpansionAnswer(expansion.matches, expansion.error));
          },
          [&](const slang::OS::EnvironmentRead& variable) {
            inputs.Record(
                EnvironmentRead{.name = std::string(variable.name)},
                VariableAnswer(variable.value));
          }},
      read);
}

// The index each kind of question is kept under, so a question one build kept
// reads back as the same question in the next.
enum class InputKind : std::uint8_t {
  kFileContentRead,
  kPathResolution,
  kPatternExpansion,
  kEnvironmentRead,
  kPathProbe,
  kDirectoryEnumeration,
  kExecutableIdentity,
  kProgramByName,
};

auto KindOf(const Input& input) -> InputKind {
  return std::visit(
      Overloaded{
          [](const FileContentRead&) { return InputKind::kFileContentRead; },
          [](const PathResolution&) { return InputKind::kPathResolution; },
          [](const PatternExpansion&) { return InputKind::kPatternExpansion; },
          [](const EnvironmentRead&) { return InputKind::kEnvironmentRead; },
          [](const PathProbe&) { return InputKind::kPathProbe; },
          [](const DirectoryEnumeration&) {
            return InputKind::kDirectoryEnumeration;
          },
          [](const ExecutableIdentity&) {
            return InputKind::kExecutableIdentity;
          },
          [](const ProgramByName&) { return InputKind::kProgramByName; }},
      input);
}

}  // namespace

auto EncodeInput(const Input& input) -> std::string {
  base::Encoder encoder;
  encoder.AddNumber(static_cast<std::uint64_t>(KindOf(input)));
  std::visit(
      Overloaded{
          [&](const PatternExpansion& expansion) {
            encoder.AddText(expansion.base.string());
            encoder.AddText(expansion.pattern);
            encoder.AddNumber(static_cast<std::uint64_t>(expansion.mode));
            encoder.AddNumber(expansion.expand_variables ? 1 : 0);
          },
          [&](const EnvironmentRead& variable) {
            encoder.AddText(variable.name);
          },
          [&](const ProgramByName& program) { encoder.AddText(program.name); },
          [&](const FileContentRead& file) {
            encoder.AddText(file.path.string());
          },
          [&](const PathResolution& resolution) {
            encoder.AddText(resolution.path.string());
          },
          [&](const PathProbe& probe) { encoder.AddText(probe.path.string()); },
          [&](const DirectoryEnumeration& directory) {
            encoder.AddText(directory.path.string());
          },
          [&](const ExecutableIdentity& program) {
            encoder.AddText(program.path.string());
          }},
      input);
  return encoder.Bytes();
}

auto DecodeInput(std::string_view bytes) -> std::optional<Input> {
  base::Decoder decoder(bytes);
  const std::optional<std::uint64_t> kind = decoder.Number();
  const std::optional<std::string_view> subject = decoder.Text();
  if (!kind.has_value() || !subject.has_value()) {
    return std::nullopt;
  }
  const std::filesystem::path path(*subject);
  std::optional<Input> input;
  switch (static_cast<InputKind>(*kind)) {
    case InputKind::kFileContentRead:
      input = FileContentRead{.path = path};
      break;
    case InputKind::kPathResolution:
      input = PathResolution{.path = path};
      break;
    case InputKind::kPatternExpansion: {
      const std::optional<std::string_view> pattern = decoder.Text();
      const std::optional<std::uint64_t> mode = decoder.Number();
      const std::optional<std::uint64_t> expand = decoder.Number();
      if (!pattern.has_value() || !mode.has_value() || !expand.has_value()) {
        return std::nullopt;
      }
      input = PatternExpansion{
          .base = path,
          .pattern = std::string(*pattern),
          .mode = static_cast<slang::GlobMode>(*mode),
          .expand_variables = *expand != 0};
      break;
    }
    case InputKind::kEnvironmentRead:
      input = EnvironmentRead{.name = std::string(*subject)};
      break;
    case InputKind::kPathProbe:
      input = PathProbe{.path = path};
      break;
    case InputKind::kDirectoryEnumeration:
      input = DirectoryEnumeration{.path = path};
      break;
    case InputKind::kExecutableIdentity:
      input = ExecutableIdentity{.path = path};
      break;
    case InputKind::kProgramByName:
      input = ProgramByName{.name = std::string(*subject)};
      break;
  }
  // Bytes that do not read back as a question -- a damaged entry, or a value
  // out of range -- are no question this build can ask, and encoding what was
  // read back gives them again only where they held one.
  if (!decoder.AtEnd() || !input.has_value() || EncodeInput(*input) != bytes) {
    return std::nullopt;
  }
  return input;
}

auto AnswerNow(const Input& input) -> std::string {
  return std::visit(
      Overloaded{
          [](const FileContentRead& read) {
            const ReadBytes whole = ReadWhole(read.path);
            return FileContentAnswer(whole.error, whole.Contents());
          },
          [](const PathResolution& resolution) {
            std::error_code ec;
            const std::filesystem::path resolved =
                std::filesystem::weakly_canonical(resolution.path, ec);
            return ResolutionAnswer(resolved, ec);
          },
          [](const PatternExpansion& expansion) {
            slang::SmallVector<std::filesystem::path> matches;
            std::error_code ec;
            slang::svGlob(
                expansion.base, expansion.pattern, expansion.mode, matches,
                expansion.expand_variables, ec);
            return ExpansionAnswer(matches, ec);
          },
          [](const EnvironmentRead& variable) {
            return VariableAnswer(ValueOf(variable.name.c_str()));
          },
          [](const PathProbe& probe) {
            std::error_code ec;
            return ProbeAnswer(std::filesystem::status(probe.path, ec).type());
          },
          [](const DirectoryEnumeration& enumeration) {
            std::error_code ec;
            return EnumerateDirectory(enumeration.path, ec).second;
          },
          [](const ExecutableIdentity& identity) {
            return IdentityOf(identity.path);
          },
          [](const ProgramByName& program) {
            return SearchAnswer(Search(program.name));
          }},
      input);
}

auto Describe(const Input& input) -> std::string {
  return std::visit(
      Overloaded{
          [](const FileContentRead& read) {
            return std::format("the contents of '{}'", read.path.string());
          },
          [](const PathResolution& resolution) {
            return std::format(
                "where '{}' resolves to", resolution.path.string());
          },
          [](const PatternExpansion& expansion) {
            return std::format(
                "what '{}' matches under '{}'", expansion.pattern,
                expansion.base.string());
          },
          [](const EnvironmentRead& variable) {
            return std::format("the environment variable {}", variable.name);
          },
          [](const PathProbe& probe) {
            return std::format("what lies at '{}'", probe.path.string());
          },
          [](const DirectoryEnumeration& enumeration) {
            return std::format(
                "the entries of '{}'", enumeration.path.string());
          },
          [](const ExecutableIdentity& identity) {
            return std::format("the program '{}'", identity.path.string());
          },
          [](const ProgramByName& program) {
            return std::format("which program '{}' names", program.name);
          }},
      input);
}

auto EncodeObservedInputs(const std::vector<ObservedInput>& inputs)
    -> std::string {
  base::Encoder encoder;
  base::Encode(encoder, inputs);
  return encoder.Bytes();
}

auto DecodeObservedInputs(std::string_view bytes)
    -> std::optional<std::vector<ObservedInput>> {
  base::Decoder decoder(bytes);
  auto inputs = base::Decode<std::vector<ObservedInput>>(decoder);
  if (!decoder.AtEnd()) {
    return std::nullopt;
  }
  return inputs;
}

void Inputs::Record(const Input& input, std::string answer) {
  std::string key = EncodeInput(input);
  const std::scoped_lock lock(mutex_);
  const auto [at, first] =
      answers_.try_emplace(key, Answered{.input = input, .answer = answer});
  if (!first && at->second.answer != answer) {
    contradicted_.insert(std::move(key));
  }
}

auto Inputs::Settled(std::span<const std::filesystem::path> own_outputs) const
    -> std::expected<std::vector<ObservedInput>, statistics::InputModified> {
  // A path is compared as the working directory makes it absolute, since a
  // question asks of a path as it was named.
  const auto absolute = [](const std::filesystem::path& path) {
    std::error_code ec;
    std::filesystem::path made = std::filesystem::absolute(path, ec);
    return ec ? path : made;
  };
  const auto is_own_output = [&](const Input& input) {
    const std::optional<std::filesystem::path> path = PathOf(input);
    return path.has_value() &&
           std::ranges::any_of(own_outputs, [&](const auto& root) {
             return paths::IsWithin(absolute(root), absolute(*path));
           });
  };
  const std::scoped_lock lock(mutex_);
  std::vector<ObservedInput> settled;
  settled.reserve(answers_.size());
  for (const auto& [key, answered] : answers_) {
    if (is_own_output(answered.input)) {
      continue;
    }
    if (contradicted_.contains(key)) {
      return std::unexpected(
          statistics::InputModified{
              .modified_input = Describe(answered.input)});
    }
    settled.push_back(ObservedInput{.input = key, .answer = answered.answer});
  }
  return settled;
}

auto Inputs::AnswerOf(const std::string& input) const
    -> std::optional<std::string> {
  const std::scoped_lock lock(mutex_);
  const auto found = answers_.find(input);
  if (found == answers_.end()) {
    return std::nullopt;
  }
  return found->second.answer;
}

Capture::Capture(Inputs& inputs)
    : front_end_(
          slang::OS::captureInputs([](const slang::OS::ObservedInput& read) {
            if (Inputs* in_force = InForce()) {
              RecordFrontEndRead(*in_force, read);
            }
          })) {
  Capturing().store(&inputs, std::memory_order_release);
}

Capture::~Capture() {
  Capturing().store(nullptr, std::memory_order_release);
}

CurrentAnswers::CurrentAnswers(const Inputs& asked) : asked_(&asked) {
}

auto CurrentAnswers::MismatchOf(std::string_view kept)
    -> std::optional<statistics::MissReason> {
  const std::optional<std::vector<ObservedInput>> inputs =
      DecodeObservedInputs(kept);
  if (!inputs.has_value()) {
    return statistics::CorruptedCacheEntry{};
  }
  for (const ObservedInput& observed : *inputs) {
    const std::optional<Input> input = DecodeInput(observed.input);
    if (!input.has_value()) {
      return statistics::CorruptedCacheEntry{};
    }
    auto [at, first] = answered_.try_emplace(observed.input);
    if (first) {
      if (std::optional<std::string> known = asked_->AnswerOf(observed.input)) {
        at->second = *std::move(known);
      } else {
        CheckingEarlierInputs() = true;
        at->second = AnswerNow(*input);
        CheckingEarlierInputs() = false;
      }
    }
    if (at->second != observed.answer) {
      return statistics::DigestMismatch{.changed_input = Describe(*input)};
    }
  }
  return std::nullopt;
}

auto ReadFile(const std::filesystem::path& path)
    -> std::expected<std::string, base::DiagMessage> {
  const ReadBytes whole = ReadWhole(path);
  Observe(
      FileContentRead{.path = path},
      FileContentAnswer(whole.error, whole.Contents()));
  if (whole.error) {
    return std::unexpected(
        base::DiagMessage(
            "cannot read '{}' ({})", path.string(), whole.error.message()));
  }
  return std::string(whole.Contents());
}

auto Exists(const std::filesystem::path& path) -> bool {
  std::error_code ec;
  const std::filesystem::file_type kind =
      std::filesystem::status(path, ec).type();
  Observe(PathProbe{.path = path}, ProbeAnswer(kind));
  return std::filesystem::exists(std::filesystem::file_status(kind));
}

auto Resolve(const std::filesystem::path& path, std::error_code& ec)
    -> std::filesystem::path {
  std::filesystem::path resolved = std::filesystem::weakly_canonical(path, ec);
  Observe(PathResolution{.path = path}, ResolutionAnswer(resolved, ec));
  return resolved;
}

auto Canonical(const std::filesystem::path& path) -> std::filesystem::path {
  std::error_code ec;
  std::filesystem::path resolved = Resolve(path, ec);
  return ec ? path : resolved;
}

auto Enumerate(const std::filesystem::path& path, std::error_code& ec)
    -> std::vector<std::filesystem::directory_entry> {
  auto [entries, answer] = EnumerateDirectory(path, ec);
  Observe(DirectoryEnumeration{.path = path}, std::move(answer));
  return std::move(entries);
}

auto FilesUnder(const std::filesystem::path& dir, std::error_code& ec)
    -> std::vector<std::filesystem::path> {
  std::vector<std::filesystem::path> files;
  std::vector<std::filesystem::path> to_read = {dir};
  while (!to_read.empty() && !ec) {
    const std::filesystem::path reading = std::move(to_read.back());
    to_read.pop_back();
    for (const std::filesystem::directory_entry& entry :
         Enumerate(reading, ec)) {
      std::error_code kind_ec;
      switch (entry.status(kind_ec).type()) {
        case std::filesystem::file_type::regular:
          files.push_back(entry.path());
          break;
        case std::filesystem::file_type::directory:
          to_read.push_back(entry.path());
          break;
        case std::filesystem::file_type::none:
        case std::filesystem::file_type::not_found:
        case std::filesystem::file_type::symlink:
        case std::filesystem::file_type::block:
        case std::filesystem::file_type::character:
        case std::filesystem::file_type::fifo:
        case std::filesystem::file_type::socket:
        case std::filesystem::file_type::unknown:
          break;
      }
    }
  }
  std::ranges::sort(files);
  return files;
}

auto FindProgramByName(std::string_view name)
    -> std::expected<std::filesystem::path, base::DiagMessage> {
  auto found = Search(name);
  Observe(ProgramByName{.name = std::string(name)}, SearchAnswer(found));
  return found;
}

auto DigestFile(const std::filesystem::path& path)
    -> std::optional<stable_hash::Fingerprint> {
  const ReadBytes whole = ReadWhole(path);
  if (whole.error) {
    Observe(FileContentRead{.path = path}, ErrorAnswer(whole.error));
    return std::nullopt;
  }
  const stable_hash::Fingerprint digest =
      stable_hash::FingerprintOfText(whole.Contents());
  Observe(FileContentRead{.path = path}, DigestAnswer(digest));
  return digest;
}

auto ReadVariable(const char* name) -> std::optional<std::string> {
  std::optional<std::string> value = ValueOf(name);
  Observe(EnvironmentRead{.name = name}, VariableAnswer(value));
  return value;
}

auto IdentifyExecutable(const std::filesystem::path& path) -> std::string {
  std::string identity = IdentityOf(path);
  Observe(ExecutableIdentity{.path = path}, identity);
  return identity;
}

}  // namespace lyra::observed
