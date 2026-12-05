#pragma once

#include <condition_variable>
#include <cstddef>
#include <filesystem>
#include <functional>
#include <map>
#include <mutex>
#include <optional>
#include <span>
#include <string_view>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/stable_hash/stable_hasher.hpp"

namespace lyra::driver {

// One step of a build applied to what it reads: the step's name, then every
// input under a label of its own. Every piece is framed by its label and its
// length, so two different sequences of inputs never produce the same stream,
// and the action is known by that stream's digest. Two actions with one digest
// are the same step on the same inputs, so whatever one produced the other
// would have.
class Action {
 public:
  explicit Action(std::string_view step);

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
  // A build told to reuse nothing kept still keeps what it performs, so the
  // entry it replaces is repaired.
  ActionCache(
      std::filesystem::path store, std::filesystem::path scratch,
      bool reuse_kept);

  // The result of `action`: the kept one when one is kept with its output
  // still there and taking one is allowed, the one another thread of this
  // build is performing when there is one, and otherwise `step` performed now
  // and kept. An action is performed at most once in a build, however many ask
  // for it, unless its step throws: the throw reaches the thread that
  // performed it, and a thread waiting on the same action performs it again.
  auto Execute(const Action& action, ActionStep step)
      -> diag::Result<ActionResult>;

  // Drops a result this cache keeps, so that the next build asking for it
  // performs the step again; one it does not keep is this build's alone and
  // goes with it. For the caller that has just watched a consumer refuse those
  // bytes, which is the only evidence there is that they had gone stale.
  void Evict(const ActionResult& result) const;

  // Where a link that optimizes the whole program keeps each module it
  // compiled, in `layout`, under a key the link derives from everything that
  // compile reads; none for a build that reuses nothing kept, since the link
  // would read what its directory holds. Each layout has a directory of its
  // own, since each tool prunes only its own files. Clearing the store reaches
  // both. A trim reaches LLVM's as it reaches the store's own entries, since
  // those are flat files named by key, and leaves GCC's to GCC, which prunes it
  // itself.
  [[nodiscard]] auto LinkTimeCacheDir(LinkTimeCache layout) const
      -> std::optional<std::filesystem::path>;

 private:
  class Claim;

  // What another thread of this build settled `digest` at, waiting while it
  // is performing it; or nothing, once this thread has claimed performing it.
  auto AwaitOrClaim(const stable_hash::Fingerprint& digest)
      -> std::optional<diag::Result<ActionResult>>;

  std::filesystem::path store_;
  std::filesystem::path scratch_;
  bool reuse_kept_;
  std::mutex mutex_;
  std::condition_variable settled_;
  // Each action a thread of this build is performing or has performed, and
  // what it came to once it has come to something.
  std::map<stable_hash::Fingerprint, std::optional<diag::Result<ActionResult>>>
      in_flight_;
};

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
