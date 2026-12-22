#pragma once

#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <optional>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"

namespace lyra::statistics {

// The numbers a run records about itself when asked, for whoever compares two
// runs or reads one: each stage's peak memory and the heap it began and ended
// with, what each body holds and what it left behind, what the build keeps to
// compose the design, how often each kind of work ran, and how long each tool
// the build ran took. Where the compiler's own time went is the trace's to say,
// so none of it is here.
//
// Nothing is recorded unless the run enables it, and every recording call is
// then a single check. Bodies are recorded from whichever thread worked on
// them. How often each kind of work ran is counted by `base::WorkCounter`,
// which enabling starts, and written with the rest.
void Enable();

// Whether the run records, for a caller whose record takes working out.
[[nodiscard]] auto Enabled() -> bool;

// How many units the run lowers and compiles at once, which is what the time a
// stage of several units took has to be read against.
void RecordWidth(std::size_t width);

// Why a build did not find the read of its design in the cache of what earlier
// builds of the same name read of it, in the reasons Bazel's action cache
// counts a miss by. Nothing was cached under the build's name; or something
// was and the most recently used of it now answers a question otherwise, which
// is what the build reads the design again for; or what was cached does not
// read back whole; or the build was told not to use the cache.
struct NotCached {};
struct DigestMismatch {
  std::string changed_input;
};
struct CorruptedCacheEntry {};
struct UnconditionalExecution {};
using MissReason = std::variant<
    NotCached, DigestMismatch, CorruptedCacheEntry, UnconditionalExecution>;

// That a build found the read of its design in the cache, or why it did not,
// as Bazel's action cache accounts a hit and a miss. A build that missed has
// stored nothing until it says otherwise, so one that ends before then, by
// any way at all, counts as having failed.
void RecordCacheHit();
void RecordCacheMiss(MissReason reason);

// Why a build that missed did not store the read of the design it made, as
// ccache counts a result it did not store. The build failed; or an input
// changed while the build read it, so what it read follows from no one set of
// inputs; or the store would not take it.
struct BuildFailed {};
struct InputModified {
  std::string modified_input;
};
struct WriteFailed {};
using NotStoredReason = std::variant<BuildFailed, InputModified, WriteFailed>;

// That a build that missed stored the read of its design for the next build,
// or why it did not.
void RecordCacheStored();
void RecordCacheNotStored(NotStoredReason reason);

// A stage that runs alone, held for as long as it runs. Its peak is the most
// memory the process or a tool it ran held from the stage's start to its end:
// one process holds every unit of a design, so the peak of the whole run says
// nothing about which stage to look at, and what a stage that compiles a
// program costs is mostly its compiler's. Stages of different units overlap and
// share one heap, so they are measured together, as the one stage that runs
// them. On a platform that cannot give a stage's own peak, the stage is
// recorded without one. Beside the peak, the bytes the C library's heap had
// handed out as the stage began and as it ended, as LLVM's `-track-memory`
// reads them around each timer, which says what a stage left held for the
// stages after it.
class StageMemory {
 public:
  explicit StageMemory(std::string_view stage);
  ~StageMemory();

  StageMemory(const StageMemory&) = delete;
  auto operator=(const StageMemory&) -> StageMemory& = delete;
  StageMemory(StageMemory&&) = delete;
  auto operator=(StageMemory&&) -> StageMemory& = delete;

 private:
  struct Recording {
    std::string stage;
    // Whether the process's high-water mark was lowered as the stage began,
    // without which what it reads at the end is not this stage's.
    bool mark_lowered = false;
    std::uint64_t heap_bytes_at_start = 0;
  };

  // Absent in a run that records nothing.
  std::optional<Recording> recording_;
};

// What a body leaves: its code, as an object or as C++ text, a header of its
// unit, or the static data its code names, as an object or as C++ text, which
// is kept apart from the code so that what the data say changes them alone.
enum class ArtifactKind : std::uint8_t {
  kObject,
  kCppSource,
  kCppHeader,
  kStaticDataObject,
  kCppStaticDataSource,
};

// A file a body left behind. A kept object is one this run took from the store
// rather than made, which is why it cost the run nothing.
struct Artifact {
  ArtifactKind kind;
  std::string name;
  std::uint64_t bytes = 0;
  bool made = true;
};

// The files the body `body` left, which is a body of the definition the source
// knows as `definition`. A body's own name is the compiler's, and only the
// definition says which of the design's text it is.
void RecordBody(
    std::string_view body, std::string_view definition,
    std::vector<Artifact> artifacts);

// That this run lowered the body `body` past HIR, rather than taking what an
// earlier build kept of that work. A body the run took whole is recorded with
// its artifacts alone.
void RecordLowered(std::string_view body);

// How many of one kind of thing a body holds.
struct Count {
  std::string kind;
  std::uint64_t held = 0;
};

// What a body holds in one of the forms it passes through, by kind. A file's
// size says how much a body left behind and not what of: a body that holds
// twice the classes and one that holds twice the statements leave the same
// bytes, and only one of them was written twice by the design.
void RecordCounts(
    std::string_view body, std::string_view form, std::vector<Count> counts);

// How many records of each kind the build holds as the design root starts,
// once every unit is lowered, which are what the design root is composed from
// and what is left of the lowerings. Each is a count, as LLVM's statistics are,
// so two runs of one tree answer alike, and a record the build starts to hold
// per instance shows as a kind that follows the design's size.
void RecordDesignRootStart(std::vector<Count> counts);

// How deeply a body nests in one of its forms, at the deepest. Not a count of
// things held: two bodies together nest no deeper than the deeper of them.
void RecordNestingDepth(
    std::string_view body, std::string_view form, std::uint64_t depth);

// How long one tool the build ran took: on the clock, and of processor time as
// the system charges it once the child has been reaped; and the most memory
// the system charges it, which it starts from what the process held as it
// started the tool, so it is read only beside the process's own, as part of
// the peak of the stage that ran the tool.
struct ChildUsage {
  std::uint64_t wall_us = 0;
  std::uint64_t cpu_us = 0;
  std::uint64_t peak_rss_bytes = 0;
};

void RecordChild(std::string command, ChildUsage usage);

auto Write(const std::filesystem::path& path)
    -> std::expected<void, base::DiagMessage>;

}  // namespace lyra::statistics
