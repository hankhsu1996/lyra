#pragma once

#include <concepts>
#include <condition_variable>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <functional>
#include <map>
#include <mutex>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>

#include "lyra/base/codec.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/driver/file_output.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/stable_hash/stable_hasher.hpp"
#include "lyra/statistics/statistics.hpp"

namespace lyra::driver {

// One step of a build applied to what it reads: the step's name, then every
// input under a label of its own. Every piece is framed by its label and its
// length, so two different sequences of inputs never produce the same stream,
// and the action is known by that stream's digest. Two actions with one digest
// are the same step on the same inputs, so whatever one produced the other
// would have. A file or a program an action reads is also an input of the
// build that runs it, which a later build finds unchanged before it skips the
// action along with the rest.
class Action {
 public:
  explicit Action(std::string_view step);

  // What the step is, as a message about the action names it.
  [[nodiscard]] auto Step() const -> std::string_view {
    return step_;
  }

  void Input(std::string_view label, std::string_view bytes);
  void InputDigest(
      std::string_view label, const stable_hash::Fingerprint& digest);
  void InputFile(std::string_view label, const std::filesystem::path& file);
  // A program named by path, identified by the file it resolves to, when that
  // file last changed, and how large it is: another installation, and an
  // upgrade in place of the same one, both change the action.
  void InputExecutable(
      std::string_view label, const std::filesystem::path& exe);

  [[nodiscard]] auto Digest() const -> stable_hash::Fingerprint;

 private:
  std::string step_;
  stable_hash::StableHasher hasher_;
};

// The digest of every file in `files`, each under its path -- relative to
// `root` where it lies under it, so a tree moved whole digests the same, and
// as given otherwise -- in a fixed order, so naming another file or editing
// one changes it. For a set no one tree holds, such as what a compiler reports
// having read.
auto DigestOfFiles(
    const std::filesystem::path& root,
    std::span<const std::filesystem::path> files) -> stable_hash::Fingerprint;

// `DigestOfFiles` of every regular file under `root`, so adding, removing,
// renaming, or editing any file there changes it. Reading a tree costs every
// byte in it, so a build reads one once and hands the digest to every action
// that reads the tree.
auto DigestOfTree(const std::filesystem::path& root)
    -> stable_hash::Fingerprint;

// The digest of what a build stating lines reads of one lowering: the
// directory a file named other than whole starts at, and where each piece of
// the lowering's source lies, in the order the lowering numbered them. Text
// moved within a body changes it, as it changes the lines that body's code
// states.
auto DigestOfLineTables(const source::LineTables& lines)
    -> stable_hash::Fingerprint;

// The digest of where each of `pieces` lies, each with the number the lowering
// gave it, in the order given: what a record of those pieces' places reads.
auto DigestOfPositions(
    std::span<const source::SpanId> pieces,
    const source::PresumedLocs& positions) -> stable_hash::Fingerprint;

// What performing an action produced: the digest of its output's bytes, where
// those bytes are now, and whether this build performed it -- the difference
// between an action that cost the build its work and one that cost it nothing.
struct ActionResult {
  stable_hash::Fingerprint digest;
  std::filesystem::path path;
  bool performed = false;
};

// Performs an action, writing its output at the path it is handed.
using ActionStep =
    std::move_only_function<diag::Result<void>(const std::filesystem::path&)>;

// Writes a record the store keeps. An output of the store the record names is
// written as the digest the store keeps it under.
class RecordEncoder : public base::Encoder {
 public:
  using base::Encoder::Interpret;

  void Interpret(const ActionResult& output) {
    base::Encode(*this, output.digest);
  }
};

// What a build does with the result an earlier build cached for an action it
// asks for. It uses it; or it performs the action as though nothing were
// cached and stores what it made in its place, which repairs an entry suspected
// of being stale; or it performs the action and stops where what it made is
// other than what was cached, as Go's build cache does when told to verify and
// rustc when told to verify the hashes of what it reuses. A step that reads
// something its action does not name, or makes other bytes from the same
// inputs, is found that way by the build that meets it rather than by a stale
// program later.
enum class CacheMode : std::uint8_t { kUse, kRebuild, kVerify };

// The results of every action a build asks for, kept across builds in two
// stores under one directory, as Bazel's remote execution API and LLVM's CAS
// keep them: the action cache, from an action's digest to the digest of its
// output, and the content-addressable storage, from a digest to the bytes it
// is the digest of. Both are written once and never changed, so nothing one
// build does can change what another reads, and identical outputs of different
// actions are kept once. An action is performed in this build's scratch
// directory, and what it produced is then copied into the store.
class ActionCache {
 public:
  ActionCache(
      std::filesystem::path store, std::filesystem::path scratch,
      CacheMode mode);

  // The result of `action`: the kept one when one is kept with its output
  // still there and the build uses the cache, the one another thread of this
  // build is performing when there is one, and otherwise `step` performed now
  // and kept where the store takes it. An action is performed at most once in
  // a build, however many ask
  // for it, unless its step throws: the throw reaches the thread that
  // performed it, and a thread waiting on the same action performs it again.
  // A build verifying what was kept throws where the output kept for `action`
  // is other than the one `step` made.
  auto Execute(const Action& action, ActionStep step)
      -> diag::Result<ActionResult>;

  // What performing `action` makes, as a value of `T` kept as one record of
  // the store, so all of it is kept and found together, as Bazel keeps an
  // action's outputs under one action result. The record an earlier build kept
  // is taken where it reads back whole and every output of the store it names
  // is still kept; otherwise `make` makes the value now, and it is kept where
  // making it reported nothing into `sink`. A record holds no diagnostic, so a
  // build that hits one prints none of what the build making it did.
  template <typename T, typename Make>
  auto Execute(const Action& action, diag::DiagnosticSink& sink, Make make)
      -> std::optional<T>;

  // The value of the record an earlier build kept for `action`, where the
  // build uses the cache. A record that does not read back whole, or names an
  // output the store no longer keeps, is dropped, so the step that made it is
  // performed again and kept anew.
  template <typename T>
  auto FindRecord(const Action& action) const -> std::optional<T>;

  // Keeps `value` as the record of `action`, for a caller that knows only
  // once the step has run whether what it made is worth keeping. The result
  // is answered whether or not the store took it.
  template <typename T>
  auto KeepRecord(const Action& action, const T& value)
      -> diag::Result<ActionResult>;

  // Keeps `observed`, the inputs a build observed, among those kept under
  // `build`, the action a build is named by before anything it reads is known,
  // as BuildXL keeps each observed path set under its weak fingerprint. Each
  // set is kept under the digest of its own text, so several stand under one
  // name, one per set of inputs a build under that name has read, and one
  // whose text no longer matches that digest is written again. Answers
  // whether the store holds the set now.
  auto KeepObservedInputs(const Action& build, std::string_view observed)
      -> bool;

  // The most recently used of the sets of observed inputs kept under `build`
  // that `mismatch_of` finds nothing wrong with, where the build uses the
  // cache; otherwise why none was found: that nothing is kept under `build`,
  // what `mismatch_of` says of the most recently used set, or that the build
  // does not use the cache. The one found counts as used, so a set no build
  // has found for a while is trimmed as an unused entry is.
  [[nodiscard]] auto FindObservedInputs(
      const Action& build,
      const std::function<std::optional<statistics::MissReason>(
          std::string_view observed)>& mismatch_of) const
      -> std::expected<std::string, statistics::MissReason>;

  // The result an earlier build kept for `action`, with its output still
  // there, where the build uses the cache; nothing otherwise. For an action
  // whose step is worth keeping only where it succeeded, which is known only
  // once it has run: the caller looks first, performs the step itself on a
  // miss, and keeps what it made through `Execute` only where it succeeded,
  // as Bazel keeps a spawn's outputs only where it exited zero.
  [[nodiscard]] auto Find(const Action& action) const
      -> std::optional<ActionResult>;

  // The bytes the store keeps under the digest `digest`, where it still keeps
  // them: an output one kept result names as another's.
  [[nodiscard]] auto Content(const stable_hash::Fingerprint& digest) const
      -> std::optional<ActionResult>;

  // Whether the store holds `result`, so a later build asking for its action
  // finds it; one it does not hold is this build's alone and goes with it.
  [[nodiscard]] auto Keeps(const ActionResult& result) const -> bool;

  // Drops a result the store holds, so that the next build asking for it
  // performs the step again. For the caller that has just watched a consumer
  // refuse those bytes, which is the only evidence there is that they had gone
  // stale.
  void Evict(const ActionResult& result) const;

  // Where a link that optimizes the whole program keeps each module it
  // compiled, in `layout`, under a key the link derives from everything that
  // compile reads; none for a build that does not use the cache, since the link
  // would read what its directory holds. Each layout has a directory of its
  // own, since each tool prunes only its own files. Clearing the store reaches
  // both. A trim reaches LLVM's as it reaches the store's own entries, since
  // those are flat files named by key, and leaves GCC's to GCC, which prunes it
  // itself.
  [[nodiscard]] auto LinkTimeCacheDir(LinkTimeCache layout) const
      -> std::optional<std::filesystem::path>;

 private:
  class Claim;

  [[nodiscard]] auto UsesCache() const -> bool;

  // What another thread of this build settled `digest` at, waiting while it
  // is performing it; or nothing, once this thread has claimed performing it.
  auto AwaitOrClaim(const stable_hash::Fingerprint& digest)
      -> std::optional<diag::Result<ActionResult>>;

  std::filesystem::path store_;
  std::filesystem::path scratch_;
  CacheMode mode_;
  std::mutex mutex_;
  std::condition_variable settled_;
  // Each action a thread of this build is performing or has performed, and
  // what it came to once it has come to something.
  std::map<stable_hash::Fingerprint, std::optional<diag::Result<ActionResult>>>
      in_flight_;
};

// Reads a record the store keeps. An output of the store the record names
// reads back as that output where the store still keeps it, and as nothing
// otherwise, so the record is not taken.
class RecordDecoder : public base::Decoder {
 public:
  RecordDecoder(std::string_view bytes, const ActionCache& actions)
      : base::Decoder(bytes), actions_(&actions) {
  }

  template <typename T>
    requires std::same_as<T, ActionResult>
  auto Read() -> std::optional<T> {
    const auto digest = base::Decode<stable_hash::Fingerprint>(*this);
    if (!digest.has_value()) {
      return std::nullopt;
    }
    return actions_->Content(*digest);
  }

 private:
  const ActionCache* actions_;
};

template <typename T, typename Make>
auto ActionCache::Execute(
    const Action& action, diag::DiagnosticSink& sink, Make make)
    -> std::optional<T> {
  if (std::optional<T> kept = FindRecord<T>(action)) {
    return kept;
  }
  const std::size_t reported = sink.Entries().size();
  std::optional<T> made = make();
  if (!made.has_value() || sink.Entries().size() != reported) {
    return made;
  }
  if (auto kept = KeepRecord(action, *made); !kept) {
    sink.Report(std::move(kept.error()));
    return std::nullopt;
  }
  return made;
}

template <typename T>
auto ActionCache::KeepRecord(const Action& action, const T& value)
    -> diag::Result<ActionResult> {
  RecordEncoder record;
  base::Encode(record, value);
  return Execute(action, [&record](const std::filesystem::path& output) {
    return WriteFile(output, record.Bytes());
  });
}

template <typename T>
auto ActionCache::FindRecord(const Action& action) const -> std::optional<T> {
  const std::optional<ActionResult> record = Find(action);
  if (!record.has_value()) {
    return std::nullopt;
  }
  std::optional<T> found;
  if (const diag::Result<std::string> bytes = ReadFile(record->path); bytes) {
    RecordDecoder decoder(*bytes, *this);
    found = base::Decode<T>(decoder);
    if (!decoder.AtEnd()) {
      found.reset();
    }
  }
  if (!found.has_value()) {
    Evict(*record);
  }
  return found;
}

// Where the store is: `override` when given, and otherwise `lyra` under the
// user's cache directory -- `XDG_CACHE_HOME`, or else `.cache` in the user's
// home, which is `HOME`, or else the home the password database records for
// the user, as LLVM, ccache and Rust find one. Absent where none of them names
// an absolute path.
//
// Nothing is created here. A command that keeps what it builds opens the
// store, so one that keeps nothing leaves no trace of having asked.
auto LocateStore(const std::optional<std::filesystem::path>& override)
    -> std::optional<std::filesystem::path>;

// The store at `located`, made where it is missing, for a command that keeps
// what it builds. Where nothing was located, or the store cannot be made or
// written in, it is refused, as Go's build cache, ccache and rustc's
// incremental directory refuse: a build that kept nothing would compile
// everything again on every run, which nothing it printed would explain.
auto OpenStore(const std::optional<std::filesystem::path>& located)
    -> diag::Result<std::filesystem::path>;

// A name to write `target` under before renaming it into place: unique to this
// writer, and beside `target`, since a rename is atomic only within one
// filesystem.
auto TemporaryBeside(const std::filesystem::path& target)
    -> std::filesystem::path;

// Copies `from` to `to` through a temporary renamed into place, so `to` is
// never seen half written. Answers false when there is no `from` to copy.
auto CopyOut(const std::filesystem::path& from, const std::filesystem::path& to)
    -> diag::Result<bool>;

// Removes every entry of the store at `located`, answering how many were
// removed. A store that is not there holds none, and nothing is made to clear
// it. Where nothing was located it is refused, as a command that builds is.
auto ClearStore(const std::optional<std::filesystem::path>& located)
    -> diag::Result<std::size_t>;

}  // namespace lyra::driver
