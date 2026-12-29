#include "lyra/driver/action_cache.hpp"

#include <algorithm>
#include <array>
#include <cerrno>
#include <charconv>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <expected>
#include <filesystem>
#include <format>
#include <fstream>
#include <functional>
#include <ios>
#include <memory>
#include <mutex>
#include <optional>
#include <pwd.h>
#include <random>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <unistd.h>
#include <utility>
#include <vector>

#include <llvm/Support/MemoryBuffer.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/observed/inputs.hpp"
#include "lyra/paths/within.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/stable_hash/stable_hasher.hpp"
#include "lyra/statistics/statistics.hpp"

namespace lyra::driver {

namespace {

// How large a trim leaves a store nobody set a limit for, which is sccache's
// default. It is a number of bytes rather than a share of the disk, since the
// free space a virtual machine or a network share reports is not what its user
// has.
constexpr std::uintmax_t kDefaultLimit = std::uintmax_t{10} << 30;

// An entry used this recently stays whatever the store's size. A build links
// from the store what it found or stored there earlier, so removing that would
// fail a build still running.
constexpr auto kInUse = std::chrono::hours{1};

// How often a trim runs at all, which is how often LLVM prunes a link's cache.
constexpr auto kTrimInterval = std::chrono::minutes{20};

// The file whose age says when the store was last trimmed.
constexpr std::string_view kTrimMarker = "trimmed";

// The file holding the size a trim leaves the store, in bytes, where one was
// set.
constexpr std::string_view kLimitFile = "limit";

// What a host compiler or the linker it drives reads of its environment that
// can change what it makes: where it looks for its own programs, headers,
// libraries and configuration, what it adds to its command line, the date it
// states, and what the linker writes for finding shared libraries. The names
// are those of ccache's list, clang's driver, GCC's manual and GNU ld's.
// Variables that change only messages, temporary files or whether a link
// succeeds are left out.
constexpr auto kHostToolVariables = std::to_array<const char*>(
    {"CCC_OVERRIDE_OPTIONS", "CLANG_CONFIG_PATH", "CLANG_NO_DEFAULT_CONFIG",
     "COMPILER_PATH", "CPATH", "CPLUS_INCLUDE_PATH", "C_INCLUDE_PATH",
     "GCC_COMPARE_DEBUG", "GCC_EXEC_PREFIX", "GNUTARGET", "LDEMULATION",
     "LD_RUN_PATH", "LIBRARY_PATH", "SOURCE_DATE_EPOCH"});

// The two stores, each a directory of entries named by a digest: the action
// cache's entries say which output an action produced, and the
// content-addressable storage's hold those outputs' bytes.
constexpr std::string_view kActionCacheDir = "ac";
constexpr std::string_view kContentDir = "cas";

// The inputs builds observed, a directory for each name a build goes by before
// it reads anything, holding one file per set of observed inputs named by its
// digest.
constexpr std::string_view kObservedInputsDir = "observed";

// What a link optimizing a whole program compiled per module, one directory
// for each layout a link may keep it in.
constexpr std::string_view kLlvmLinkTimeDir = "thinlto";
constexpr std::string_view kGccLinkTimeDir = "gcc-lto";

// The files of the directory `dir` named by key.
void AddFilesOf(
    const std::filesystem::path& dir,
    std::vector<std::filesystem::path>& entries) {
  std::error_code ec;
  for (const auto& entry : std::filesystem::directory_iterator(dir, ec)) {
    std::error_code entry_ec;
    if (entry.is_regular_file(entry_ec)) {
      entries.push_back(entry.path());
    }
  }
}

// The directory of each name a build goes by that holds observed inputs.
auto BuildNamesOf(const std::filesystem::path& store)
    -> std::vector<std::filesystem::path> {
  std::vector<std::filesystem::path> names;
  std::error_code ec;
  for (const auto& name :
       std::filesystem::directory_iterator(store / kObservedInputsDir, ec)) {
    names.push_back(name.path());
  }
  return names;
}

// Every entry the store trims: each file in each directory whose files are
// named by key, and each set of observed inputs under each name a build goes
// by.
auto EntriesOf(const std::filesystem::path& store)
    -> std::vector<std::filesystem::path> {
  std::vector<std::filesystem::path> entries;
  for (const std::string_view dir :
       {kActionCacheDir, kContentDir, kLlvmLinkTimeDir}) {
    AddFilesOf(store / dir, entries);
  }
  for (const std::filesystem::path& name : BuildNamesOf(store)) {
    AddFilesOf(name, entries);
  }
  return entries;
}

// Every file the store keeps for a later build, whoever trims it: what the
// store trims, and GCC's cache, laid out as GCC lays it out.
auto FilesOf(const std::filesystem::path& store)
    -> std::vector<std::filesystem::path> {
  std::vector<std::filesystem::path> files = EntriesOf(store);
  std::error_code ec;
  for (const auto& entry : std::filesystem::recursive_directory_iterator(
           store / kGccLinkTimeDir, ec)) {
    std::error_code entry_ec;
    if (entry.is_regular_file(entry_ec)) {
      files.push_back(entry.path());
    }
  }
  return files;
}

// Removes the directory of each name a build goes by that no longer holds any
// observed inputs; one a concurrent build has just written into is not empty,
// and stays.
void RemoveEmptyBuildNames(const std::filesystem::path& store) {
  for (const std::filesystem::path& name : BuildNamesOf(store)) {
    std::error_code ec;
    std::filesystem::remove(name, ec);
  }
}

// Read as a compiler reads its inputs, mapped when large and read whole when
// small, so hashing a file costs its bytes once. A file that cannot be read is
// the empty text.
auto ReadWholeFile(const std::filesystem::path& path)
    -> std::unique_ptr<llvm::MemoryBuffer> {
  auto buffer = llvm::MemoryBuffer::getFile(path.string());
  if (!buffer) {
    return llvm::MemoryBuffer::getMemBuffer("", path.string());
  }
  return std::move(*buffer);
}

// The digest of a file an action reads, which a build that skips the action
// still has to see unchanged. A file that cannot be read is the empty text, so
// it names the same way every time rather than failing a build that may not
// need it.
auto DigestOfInputFile(const std::filesystem::path& file)
    -> stable_hash::Fingerprint {
  return observed::DigestFile(file).value_or(
      stable_hash::FingerprintOfText({}));
}

void MarkUsed(const std::filesystem::path& entry) {
  std::error_code ignored;
  std::filesystem::last_write_time(
      entry, std::filesystem::file_time_type::clock::now(), ignored);
}

auto EntryPath(
    const std::filesystem::path& store, std::string_view dir,
    const stable_hash::Fingerprint& digest) -> std::filesystem::path {
  return store / dir / stable_hash::HexOf(digest);
}

// The digest of a file's bytes, which is what the content-addressable storage
// keeps it under.
auto DigestOfFile(const std::filesystem::path& file)
    -> diag::Result<stable_hash::Fingerprint> {
  std::error_code ec;
  if (!std::filesystem::is_regular_file(file, ec)) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot read '{}'", file.string());
  }
  return stable_hash::FingerprintOfText(ReadWholeFile(file)->getBuffer());
}

// Whether the bytes at `path` are the ones `digest` is the digest of.
auto HoldsBytesOf(
    const std::filesystem::path& path, const stable_hash::Fingerprint& digest)
    -> bool {
  const auto held = DigestOfFile(path);
  return held.has_value() && *held == digest;
}

// The bytes the content-addressable storage keeps under `digest`, if it still
// keeps them. A file of that name holding other bytes stays where it is:
// another build may have put the right ones in its place since it was read, and
// what makes them again replaces it. The file is marked used before it is read,
// since a trim may run for as long as reading it takes.
auto KeptContent(
    const std::filesystem::path& store, const stable_hash::Fingerprint& digest)
    -> std::optional<ActionResult> {
  const auto path = EntryPath(store, kContentDir, digest);
  MarkUsed(path);
  if (!HoldsBytesOf(path, digest)) {
    return std::nullopt;
  }
  return ActionResult{.digest = digest, .path = path, .performed = false};
}

// The output the action cache records for `digest`, if it is still in the
// content-addressable storage. One whose output has been trimmed, discarded or
// damaged is a miss.
auto Kept(
    const std::filesystem::path& store, const stable_hash::Fingerprint& digest)
    -> std::optional<ActionResult> {
  const auto entry = EntryPath(store, kActionCacheDir, digest);
  std::error_code ec;
  if (!std::filesystem::is_regular_file(entry, ec)) {
    return std::nullopt;
  }
  const auto output =
      stable_hash::FingerprintOfHex(ReadWholeFile(entry)->getBuffer());
  if (!output) {
    return std::nullopt;
  }
  std::optional<ActionResult> kept = KeptContent(store, *output);
  if (kept.has_value()) {
    MarkUsed(entry);
  }
  return kept;
}

// Keeps `bytes` in the store under `path`, written whole or not at all, and
// answers whether it is there now.
auto KeepAt(const std::filesystem::path& path, std::string_view bytes) -> bool {
  std::error_code ec;
  std::filesystem::create_directories(path.parent_path(), ec);
  if (ec) {
    return false;
  }
  const auto temporary = TemporaryBeside(path);
  {
    std::ofstream out(temporary, std::ios::binary);
    out.write(bytes.data(), static_cast<std::streamsize>(bytes.size()));
    // A disk with no room answers only once the bytes leave the buffer.
    out.close();
    if (!out) {
      std::filesystem::remove(temporary, ec);
      return false;
    }
  }
  std::filesystem::rename(temporary, path, ec);
  if (ec) {
    std::filesystem::remove(temporary, ec);
    return false;
  }
  return true;
}

// Keeps a copy of `made`, whose bytes have the digest `digest`, in the
// content-addressable storage, unless the same bytes are there already, and
// answers whether they are there now.
auto KeepCopy(
    const std::filesystem::path& store, const std::filesystem::path& made,
    const stable_hash::Fingerprint& digest) -> bool {
  if (KeptContent(store, digest).has_value()) {
    return true;
  }
  const auto kept = EntryPath(store, kContentDir, digest);
  std::error_code ec;
  std::filesystem::create_directories(kept.parent_path(), ec);
  if (ec) {
    return false;
  }
  return CopyOut(made, kept).has_value();
}

struct StoredEntry {
  std::filesystem::file_time_type last_use;
  std::uintmax_t size;
  std::filesystem::path path;
};

// Every entry the store trims, least recently used first. One another build
// removes meanwhile is left out.
auto LeastRecentlyUsedFirst(const std::filesystem::path& store)
    -> std::vector<StoredEntry> {
  std::vector<StoredEntry> entries;
  for (std::filesystem::path& path : EntriesOf(store)) {
    std::error_code use_ec;
    std::error_code size_ec;
    const auto last_use = std::filesystem::last_write_time(path, use_ec);
    const auto size = std::filesystem::file_size(path, size_ec);
    if (!use_ec && !size_ec) {
      entries.push_back(
          {.last_use = last_use, .size = size, .path = std::move(path)});
    }
  }
  std::ranges::sort(entries, {}, &StoredEntry::last_use);
  return entries;
}

// The size a trim leaves the store: what was set for it, and the default where
// nothing was or the file does not read back as a number.
auto LimitOf(const std::filesystem::path& store) -> std::uintmax_t {
  const std::unique_ptr<llvm::MemoryBuffer> file =
      ReadWholeFile(store / kLimitFile);
  std::uintmax_t limit = 0;
  const auto read =
      std::from_chars(file->getBufferStart(), file->getBufferEnd(), limit);
  if (read.ec != std::errc{} || read.ptr != file->getBufferEnd()) {
    return kDefaultLimit;
  }
  return limit;
}

auto TrimIsDue(
    const std::filesystem::path& store, std::filesystem::file_time_type now)
    -> bool {
  std::error_code ec;
  const auto last_trim =
      std::filesystem::last_write_time(store / kTrimMarker, ec);
  return ec || now - last_trim >= kTrimInterval;
}

void MarkTrimmed(
    const std::filesystem::path& store, std::filesystem::file_time_type now) {
  const auto marker = store / kTrimMarker;
  std::ofstream{marker}.flush();
  std::error_code ignored;
  std::filesystem::last_write_time(marker, now, ignored);
}

// Removes the least recently used entries until the store is within its size,
// stopping at the first a running build may still read. A later build that asks
// for a removed one performs its action again.
void TrimStore(
    const std::filesystem::path& store, std::filesystem::file_time_type now) {
  const std::uintmax_t limit = LimitOf(store);
  const std::vector<StoredEntry> entries = LeastRecentlyUsedFirst(store);
  std::uintmax_t size = 0;
  for (const StoredEntry& entry : entries) {
    size += entry.size;
  }
  for (const StoredEntry& entry : entries) {
    if (size <= limit || now - entry.last_use <= kInUse) {
      break;
    }
    // Asked again, since another build may have used it while the store was
    // walked. One another trim has removed counts as removed.
    std::error_code ec;
    const auto last_use = std::filesystem::last_write_time(entry.path, ec);
    if (!ec && last_use != entry.last_use) {
      continue;
    }
    std::filesystem::remove(entry.path, ec);
    if (!ec) {
      size -= entry.size;
    }
  }
  RemoveEmptyBuildNames(store);
}

auto NoStoreLocated() -> diag::Diagnostic {
  return diag::Make(
             diag::DiagCode::kHostIoError,
             "no cache directory is known, since neither XDG_CACHE_HOME nor "
             "HOME names an absolute path and no home is recorded for this "
             "user")
      .WithNote("name one with '--cache-dir'");
}

// `value` as a directory, where it is an absolute path. A relative one would
// name a different directory from every working directory, which the base
// directory specification rules out.
auto AbsoluteDirectory(const char* value)
    -> std::optional<std::filesystem::path> {
  if (value == nullptr || !std::filesystem::path(value).is_absolute()) {
    return std::nullopt;
  }
  return std::filesystem::path(value);
}

// The home the password database records for the user running this process,
// sized as LLVM's `home_directory` sizes the lookup.
auto RegisteredHome() -> std::optional<std::filesystem::path> {
  constexpr std::size_t kFallbackSize = 16384;
  const auto size = sysconf(_SC_GETPW_R_SIZE_MAX);
  std::vector<char> buffer(
      size > 0 ? static_cast<std::size_t>(size) : kFallbackSize);
  passwd entry{};
  passwd* found = nullptr;
  if (getpwuid_r(getuid(), &entry, buffer.data(), buffer.size(), &found) != 0 ||
      found == nullptr) {
    return std::nullopt;
  }
  return AbsoluteDirectory(found->pw_dir);
}

}  // namespace

Action::Action(std::string_view step) : step_(step) {
  Input("step", step);
}

void Action::Input(std::string_view label, std::string_view bytes) {
  hasher_.AddText(label);
  hasher_.AddText(bytes);
}

void Action::InputDigest(
    std::string_view label, const stable_hash::Fingerprint& digest) {
  hasher_.AddText(label);
  hasher_.AddFingerprint(digest);
}

void Action::InputFile(
    std::string_view label, const std::filesystem::path& file) {
  InputDigest(label, DigestOfInputFile(file));
}

void Action::InputExecutable(
    std::string_view label, const std::filesystem::path& exe) {
  Input(label, observed::IdentifyExecutable(exe));
}

void Action::InputHostTool(
    std::string_view label, const std::filesystem::path& exe) {
  InputExecutable(label, exe);
  for (const char* const name : kHostToolVariables) {
    // A variable set to nothing is not one left unset: GCC reads an empty
    // CPATH element as the working directory.
    const std::optional<std::string> value = observed::ReadVariable(name);
    hasher_.AddText(name);
    hasher_.AddNumber(value.has_value() ? 1 : 0);
    hasher_.AddText(value.value_or(""));
  }
}

auto Action::Digest() const -> stable_hash::Fingerprint {
  return hasher_.Finish();
}

auto DigestOfFiles(
    const std::filesystem::path& root,
    std::span<const std::filesystem::path> files) -> stable_hash::Fingerprint {
  std::vector<std::pair<std::string, std::filesystem::path>> named;
  named.reserve(files.size());
  for (const auto& file : files) {
    const auto normal = file.lexically_normal();
    const auto named_as =
        paths::IsWithin(root, normal)
            ? normal.lexically_relative(root.lexically_normal())
            : normal;
    named.emplace_back(named_as.generic_string(), normal);
  }
  std::ranges::sort(named);
  const auto [first, last] = std::ranges::unique(named);
  named.erase(first, last);
  stable_hash::StableHasher hasher;
  hasher.AddNumber(named.size());
  for (const auto& [name, file] : named) {
    hasher.AddText(name);
    hasher.AddFingerprint(DigestOfInputFile(file));
  }
  return hasher.Finish();
}

auto DigestOfTree(const std::filesystem::path& root)
    -> stable_hash::Fingerprint {
  // A tree that cannot be read whole digests what could be read, which an
  // edit to the tree still changes.
  std::error_code ec;
  return DigestOfFiles(root, observed::FilesUnder(root, ec));
}

namespace {

void AddPositionOf(
    stable_hash::StableHasher& hasher, const source::PresumedLocs& positions,
    source::SpanId piece) {
  const std::optional<source::PresumedLoc> at = positions.PresumedLocOf(piece);
  hasher.AddNumber(at.has_value() ? 1 : 0);
  if (at.has_value()) {
    hasher.AddText(at->file);
    hasher.AddNumber(at->line);
    hasher.AddNumber(at->column);
  }
}

}  // namespace

auto DigestOfLineTables(const source::LineTables& lines)
    -> stable_hash::Fingerprint {
  stable_hash::StableHasher hasher;
  hasher.AddText(lines.compilation_directory.generic_string());
  const std::vector<source::SpanId> pieces = lines.positions->Pieces();
  hasher.AddNumber(pieces.size());
  for (const source::SpanId piece : pieces) {
    AddPositionOf(hasher, *lines.positions, piece);
  }
  return hasher.Finish();
}

auto DigestOfPositions(
    std::span<const source::SpanId> pieces,
    const source::PresumedLocs& positions) -> stable_hash::Fingerprint {
  stable_hash::StableHasher hasher;
  hasher.AddNumber(pieces.size());
  for (const source::SpanId piece : pieces) {
    hasher.Interpret(piece.owner);
    hasher.Interpret(piece.local_id);
    AddPositionOf(hasher, positions, piece);
  }
  return hasher.Finish();
}

// A thread's claim on performing one action. Settling it hands what the
// action came to to every thread waiting on it; a claim never settled, because
// the step threw, is withdrawn instead, so a waiting thread claims the action
// itself rather than waiting on a result nobody is going to produce.
class ActionCache::Claim {
 public:
  Claim(ActionCache& cache, const stable_hash::Fingerprint& digest)
      : cache_(&cache), digest_(digest) {
  }
  Claim(const Claim&) = delete;
  Claim(Claim&&) = delete;
  auto operator=(const Claim&) -> Claim& = delete;
  auto operator=(Claim&&) -> Claim& = delete;

  ~Claim() {
    if (published_) {
      return;
    }
    {
      const std::scoped_lock lock(cache_->mutex_);
      cache_->in_flight_.erase(digest_);
    }
    cache_->settled_.notify_all();
  }

  void Settle(const diag::Result<ActionResult>& result) {
    {
      const std::scoped_lock lock(cache_->mutex_);
      cache_->in_flight_.at(digest_) = result;
    }
    published_ = true;
    cache_->settled_.notify_all();
  }

 private:
  ActionCache* cache_;
  stable_hash::Fingerprint digest_;
  bool published_ = false;
};

ActionCache::ActionCache(
    std::filesystem::path store, std::filesystem::path scratch, CacheMode mode)
    : store_(std::move(store)),
      scratch_(std::move(scratch)),
      mode_(mode),
      marked_used_(std::filesystem::file_time_type::clock::now()) {
}

auto ActionCache::HandOut(std::optional<ActionResult> result)
    -> std::optional<ActionResult> {
  if (result.has_value() && Keeps(*result)) {
    const std::scoped_lock lock(mutex_);
    handed_out_.insert(result->digest);
  }
  return result;
}

// Marked at least as often as a trim may run, so what this build was handed is
// never as old as the time after which another build's trim may take it. The
// store is marked trimmed as soon as a trim is found due, so another thread or
// build that asks meanwhile does not walk the store as well.
void ActionCache::MakeRoom() {
  const auto now = std::filesystem::file_time_type::clock::now();
  bool trims = false;
  {
    const std::scoped_lock lock(mutex_);
    trims = TrimIsDue(store_, now);
    if (trims) {
      MarkTrimmed(store_, now);
    }
    if (trims || now - marked_used_ >= kTrimInterval) {
      for (const stable_hash::Fingerprint& digest : handed_out_) {
        MarkUsed(EntryPath(store_, kContentDir, digest));
      }
      marked_used_ = now;
    }
  }
  if (trims) {
    TrimStore(store_, now);
  }
}

// The store is trimmed first, so one that filled the disk makes room for the
// step's output. An output that cannot be kept makes the next build slower and
// fails nothing, so this build then reads it where the step wrote it, and the
// action is recorded only once its output is in the store. The result names the
// store's copy only once the store holds both, so whoever records it knows a
// later build will find it.
auto ActionCache::Perform(
    const stable_hash::Fingerprint& digest, ActionStep step)
    -> diag::Result<ActionResult> {
  MakeRoom();
  const auto dir = scratch_ / "actions" / stable_hash::HexOf(digest);
  std::error_code ec;
  std::filesystem::create_directories(dir, ec);
  if (ec) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot create '{}' ({})", dir.string(),
        ec.message());
  }
  const auto made = dir / "output";
  if (auto performed = step(made); !performed) {
    return std::unexpected(std::move(performed.error()));
  }
  auto output = DigestOfFile(made);
  if (!output) {
    return std::unexpected(std::move(output.error()));
  }
  ActionResult result{.digest = *output, .path = made, .performed = true};
  if (KeepCopy(store_, made, *output) &&
      KeepAt(
          EntryPath(store_, kActionCacheDir, digest),
          stable_hash::HexOf(*output))) {
    result.path = EntryPath(store_, kContentDir, *output);
  }
  return *HandOut(std::move(result));
}

auto ActionCache::UsesCache() const -> bool {
  switch (mode_) {
    case CacheMode::kUse:
      return true;
    case CacheMode::kRebuild:
    case CacheMode::kVerify:
      return false;
  }
  std::unreachable();
}

auto ActionCache::Execute(const Action& action, ActionStep step)
    -> diag::Result<ActionResult> {
  const stable_hash::Fingerprint digest = action.Digest();
  std::optional<ActionResult> to_verify;
  switch (mode_) {
    case CacheMode::kUse:
      if (auto kept = HandOut(Kept(store_, digest))) {
        return *std::move(kept);
      }
      break;
    case CacheMode::kRebuild:
      break;
    case CacheMode::kVerify:
      if (action.HasReproducibleOutput()) {
        to_verify = Kept(store_, digest);
      } else if (auto kept = HandOut(Kept(store_, digest))) {
        return *std::move(kept);
      }
      break;
  }
  if (auto shared = AwaitOrClaim(digest)) {
    return *std::move(shared);
  }
  Claim claim(*this, digest);
  diag::Result<ActionResult> result = Perform(digest, std::move(step));
  if (result && to_verify && result->digest != to_verify->digest) {
    throw InternalError(
        std::format(
            "the store keeps for '{}' an output other than what performing it "
            "makes now, so the step reads something the action does not name, "
            "or makes other bytes from the same inputs",
            action.Step()));
  }
  claim.Settle(result);
  return result;
}

auto ActionCache::Find(const Action& action) -> std::optional<ActionResult> {
  if (!UsesCache()) {
    return std::nullopt;
  }
  return HandOut(Kept(store_, action.Digest()));
}

auto ActionCache::KeepObservedInputs(
    const Action& build, std::string_view observed) -> bool {
  const std::filesystem::path entry =
      store_ / kObservedInputsDir / stable_hash::HexOf(build.Digest()) /
      stable_hash::HexOf(stable_hash::FingerprintOfText(observed));
  // An entry is named by the digest of its bytes, so one already there with
  // other bytes was damaged, and is written again in its place.
  std::error_code ec;
  if (std::filesystem::is_regular_file(entry, ec) &&
      std::string_view(ReadWholeFile(entry)->getBuffer()) == observed) {
    MarkUsed(entry);
    return true;
  }
  return KeepAt(entry, observed);
}

auto ActionCache::FindObservedInputs(
    const Action& build,
    const std::function<std::optional<statistics::MissReason>(
        std::string_view observed)>& mismatch_of) const
    -> std::expected<std::string, statistics::MissReason> {
  if (!UsesCache()) {
    return std::unexpected(statistics::UnconditionalExecution{});
  }
  std::vector<std::filesystem::path> kept;
  AddFilesOf(
      store_ / kObservedInputsDir / stable_hash::HexOf(build.Digest()), kept);
  std::vector<std::pair<std::filesystem::file_time_type, std::filesystem::path>>
      by_use;
  by_use.reserve(kept.size());
  for (std::filesystem::path& entry : kept) {
    std::error_code ec;
    const auto used = std::filesystem::last_write_time(entry, ec);
    if (!ec) {
      by_use.emplace_back(used, std::move(entry));
    }
  }
  std::ranges::sort(by_use, std::ranges::greater{});
  std::optional<statistics::MissReason> most_recent;
  for (const auto& [used, entry] : by_use) {
    std::string observed(ReadWholeFile(entry)->getBuffer());
    std::optional<statistics::MissReason> mismatch = mismatch_of(observed);
    if (!mismatch) {
      MarkUsed(entry);
      return observed;
    }
    if (!most_recent) {
      most_recent = std::move(mismatch);
    }
  }
  return std::unexpected(
      std::move(most_recent).value_or(statistics::NotCached{}));
}

auto ActionCache::Content(const stable_hash::Fingerprint& digest)
    -> std::optional<ActionResult> {
  return HandOut(KeptContent(store_, digest));
}

// The entry for `digest` is looked for afresh on every wake, because a claim
// withdrawn while this thread waited has erased it, and then this thread is
// the one to claim it.
auto ActionCache::AwaitOrClaim(const stable_hash::Fingerprint& digest)
    -> std::optional<diag::Result<ActionResult>> {
  std::unique_lock lock(mutex_);
  while (true) {
    const auto [found, first] = in_flight_.try_emplace(digest);
    if (first) {
      return std::nullopt;
    }
    if (found->second.has_value()) {
      diag::Result<ActionResult> shared = *found->second;
      if (shared) {
        shared->performed = false;
      }
      return shared;
    }
    settled_.wait(lock);
  }
}

auto ActionCache::Keeps(const ActionResult& result) const -> bool {
  return result.path == EntryPath(store_, kContentDir, result.digest);
}

void ActionCache::Evict(const ActionResult& result) const {
  if (!Keeps(result)) {
    return;
  }
  std::error_code ec;
  std::filesystem::remove(result.path, ec);
}

auto ActionCache::LinkTimeCacheDir(LinkTimeCache layout) const
    -> std::optional<std::filesystem::path> {
  if (!UsesCache()) {
    return std::nullopt;
  }
  switch (layout) {
    case LinkTimeCache::kLlvm:
      return store_ / kLlvmLinkTimeDir;
    case LinkTimeCache::kGcc:
      return store_ / kGccLinkTimeDir;
  }
  std::unreachable();
}

auto LocateStore(const std::optional<std::filesystem::path>& override)
    -> std::optional<std::filesystem::path> {
  if (override) {
    return std::filesystem::absolute(*override);
  }
  if (auto base = AbsoluteDirectory(std::getenv("XDG_CACHE_HOME"))) {
    return *base / "lyra";
  }
  std::optional<std::filesystem::path> home =
      AbsoluteDirectory(std::getenv("HOME"));
  if (!home) {
    home = RegisteredHome();
  }
  if (!home) {
    return std::nullopt;
  }
  return *home / ".cache" / "lyra";
}

auto OpenStore(const std::optional<std::filesystem::path>& located)
    -> diag::Result<std::filesystem::path> {
  if (!located) {
    return std::unexpected(NoStoreLocated());
  }
  const auto refused = [&](std::string_view verb, std::string_view why) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostIoError,
            "cannot {} the cache directory '{}' ({})", verb, located->string(),
            why)
            .WithNote("name another with '--cache-dir'"));
  };
  // A directory that is there may still take no writes, and every entry would
  // then fail to be kept, so a file is written in each before it is trusted.
  for (const std::string_view dir : {kActionCacheDir, kContentDir}) {
    const std::filesystem::path path = *located / dir;
    std::error_code ec;
    std::filesystem::create_directories(path, ec);
    if (ec) {
      return refused("create", ec.message());
    }
    const std::filesystem::path probe = TemporaryBeside(path / "probe");
    errno = 0;
    if (!std::ofstream(probe)) {
      return refused("write in", std::generic_category().message(errno));
    }
    std::filesystem::remove(probe, ec);
  }
  return *located;
}

auto TemporaryBeside(const std::filesystem::path& target)
    -> std::filesystem::path {
  std::random_device random;
  return target.parent_path() / std::format(
                                    ".{}.tmp.{:08x}{:08x}",
                                    target.filename().string(), random(),
                                    random());
}

auto CopyOut(const std::filesystem::path& from, const std::filesystem::path& to)
    -> diag::Result<void> {
  const auto temporary = TemporaryBeside(to);
  std::error_code ec;
  std::filesystem::copy_file(from, temporary, ec);
  if (ec) {
    std::error_code ignored;
    std::filesystem::remove(temporary, ignored);
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot copy '{}' to '{}' ({})",
        from.string(), to.string(), ec.message());
  }
  std::filesystem::permissions(
      temporary, std::filesystem::status(from, ec).permissions(),
      std::filesystem::perm_options::replace, ec);
  std::filesystem::rename(temporary, to, ec);
  if (ec) {
    std::error_code ignored;
    std::filesystem::remove(temporary, ignored);
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot write '{}' ({})", to.string(),
        ec.message());
  }
  return {};
}

auto ClearStore(const std::optional<std::filesystem::path>& located)
    -> diag::Result<std::size_t> {
  if (!located) {
    return std::unexpected(NoStoreLocated());
  }
  std::size_t removed = 0;
  for (const std::filesystem::path& file : FilesOf(*located)) {
    std::error_code ec;
    if (std::filesystem::remove(file, ec)) {
      ++removed;
    }
  }
  RemoveEmptyBuildNames(*located);
  return removed;
}

auto UsageOf(const std::optional<std::filesystem::path>& located)
    -> diag::Result<StoreUsage> {
  if (!located) {
    return std::unexpected(NoStoreLocated());
  }
  StoreUsage usage{.size = 0, .limit = LimitOf(*located)};
  for (const StoredEntry& entry : LeastRecentlyUsedFirst(*located)) {
    usage.size += entry.size;
  }
  return usage;
}

auto LimitStore(
    const std::optional<std::filesystem::path>& located, std::uintmax_t limit)
    -> diag::Result<void> {
  const auto store = OpenStore(located);
  if (!store) {
    return std::unexpected(store.error());
  }
  const std::filesystem::path file = *store / kLimitFile;
  if (!KeepAt(file, std::to_string(limit))) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot write '{}'", file.string());
  }
  TrimStore(*store, std::filesystem::file_time_type::clock::now());
  return {};
}

}  // namespace lyra::driver
