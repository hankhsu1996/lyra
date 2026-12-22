#include "lyra/statistics/statistics.hpp"

#include <algorithm>
#include <atomic>
#include <charconv>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <fstream>
#include <functional>
#include <iterator>
#include <malloc.h>
#include <map>
#include <memory>
#include <mutex>
#include <nlohmann/json.hpp>
#include <optional>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/work_counter.hpp"

namespace lyra::statistics {

namespace {

struct StagePeak {
  std::string name;
  // Absent where the platform offers no reading of it.
  std::optional<std::uint64_t> peak_rss_bytes;
  std::uint64_t heap_bytes_at_start = 0;
  std::uint64_t heap_bytes_at_end = 0;
};

struct FormCounts {
  std::string form;
  std::vector<Count> counts;
};

struct FormDepth {
  std::string form;
  std::uint64_t depth = 0;
};

struct BodyRecord {
  std::string definition;
  bool lowered = false;
  std::vector<Artifact> artifacts;
  // In the order the body passed through its forms.
  std::vector<FormCounts> forms;
  std::vector<FormDepth> depths;
};

struct ChildRecord {
  std::string command;
  ChildUsage usage;
};

struct State {
  std::atomic<bool> enabled = false;
  std::mutex lock;
  std::size_t width = 0;
  // A hit, or why the build missed; absent for a command that builds no
  // program, and so never looks.
  std::optional<std::expected<void, MissReason>> cache_lookup;
  // Stored, or why not; absent for a build that hit, and so made nothing to
  // store.
  std::optional<std::expected<void, NotStoredReason>> cache_store;
  std::vector<StagePeak> stages;
  // By name: a body is recorded once per form and once for what it left, from
  // whichever thread reached each, and bodies finish in whatever order the
  // threads took them, so the name is both what joins a body's records and
  // what makes two runs of one design list their bodies alike.
  std::map<std::string, BodyRecord, std::less<>> bodies;
  std::vector<Count> design_root_start;
  std::vector<ChildRecord> children;
  // The most memory a tool reaped since the running stage began held.
  std::uint64_t tools_peak_rss_bytes = 0;
};

auto TheState() -> State& {
  static State state;
  return state;
}

// Linux keeps the process's high-water mark of resident memory and lets the
// process lower it to what it holds now, which is what makes a peak per stage
// readable. Where the mark cannot be lowered or read, a stage is recorded
// without one: a number standing in for it would be a measurement nobody made.
auto ResetPeakResidentSize() -> bool {
  std::ofstream clear("/proc/self/clear_refs");
  clear << "5";
  clear.flush();
  return clear.good();
}

auto PeakResidentSize() -> std::optional<std::uint64_t> {
  std::ifstream status("/proc/self/status");
  std::string line;
  while (std::getline(status, line)) {
    constexpr std::string_view kField = "VmHWM:";
    if (!line.starts_with(kField)) {
      continue;
    }
    const std::string_view value = std::string_view(line).substr(kField.size());
    const std::size_t start = value.find_first_not_of(" \t");
    if (start == std::string_view::npos) {
      return std::nullopt;
    }
    const std::string_view digits = value.substr(start);
    std::uint64_t kib = 0;
    if (std::from_chars(
            std::to_address(digits.begin()), std::to_address(digits.end()), kib)
            .ec != std::errc{}) {
      return std::nullopt;
    }
    return kib * 1024;
  }
  return std::nullopt;
}

// The bytes the C library's heap has handed out and not had back, as LLVM's
// `sys::Process::GetMallocUsage` reads them.
auto MallocUsage() -> std::uint64_t {
  return mallinfo2().uordblks;
}

auto KindName(ArtifactKind kind) -> std::string_view {
  switch (kind) {
    case ArtifactKind::kObject:
      return "object";
    case ArtifactKind::kCppSource:
      return "C++ source";
    case ArtifactKind::kCppHeader:
      return "C++ header";
    case ArtifactKind::kStaticDataObject:
      return "static data object";
    case ArtifactKind::kCppStaticDataSource:
      return "C++ static data source";
  }
  throw InternalError("an artifact kind has no name");
}

auto BodyNamed(State& state, std::string_view body) -> BodyRecord& {
  const auto found = state.bodies.find(body);
  return found != state.bodies.end()
             ? found->second
             : state.bodies.emplace(std::string(body), BodyRecord{})
                   .first->second;
}

// How the build looked its design up and what became of the read it made, in
// the words Bazel and ccache count each by; null for a command that never
// looked.
auto DesignCacheJson(const State& state) -> nlohmann::ordered_json {
  if (!state.cache_lookup.has_value()) {
    return nullptr;
  }
  const std::expected<void, MissReason>& lookup = *state.cache_lookup;
  nlohmann::ordered_json cache = {{"hit", lookup.has_value()}};
  if (!lookup) {
    std::visit(
        Overloaded{
            [&](const NotCached&) { cache["miss_reason"] = "not_cached"; },
            [&](const DigestMismatch& mismatch) {
              cache["miss_reason"] = "digest_mismatch";
              cache["changed_input"] = mismatch.changed_input;
            },
            [&](const CorruptedCacheEntry&) {
              cache["miss_reason"] = "corrupted_cache_entry";
            },
            [&](const UnconditionalExecution&) {
              cache["miss_reason"] = "unconditional_execution";
            }},
        lookup.error());
  }
  if (state.cache_store.has_value()) {
    const std::expected<void, NotStoredReason>& store = *state.cache_store;
    cache["stored"] = store.has_value();
    if (!store) {
      std::visit(
          Overloaded{
              [&](const BuildFailed&) {
                cache["not_stored_reason"] = "build_failed";
              },
              [&](const InputModified& modified) {
                cache["not_stored_reason"] = "input_modified";
                cache["modified_input"] = modified.modified_input;
              },
              [&](const WriteFailed&) {
                cache["not_stored_reason"] = "write_failed";
              }},
          store.error());
    }
  }
  return cache;
}

}  // namespace

void Enable() {
  TheState().enabled = true;
  base::StartCountingWork();
}

auto Enabled() -> bool {
  return TheState().enabled;
}

void RecordWidth(std::size_t width) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.width = width;
}

void RecordCacheHit() {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.cache_lookup.emplace();
}

void RecordCacheMiss(MissReason reason) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.cache_lookup = std::unexpected(std::move(reason));
  state.cache_store = std::unexpected(BuildFailed{});
}

void RecordCacheStored() {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.cache_store.emplace();
}

void RecordCacheNotStored(NotStoredReason reason) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.cache_store = std::unexpected(std::move(reason));
}

StageMemory::StageMemory(std::string_view stage) {
  if (!Enabled()) {
    return;
  }
  recording_.emplace(
      Recording{
          .stage = std::string(stage),
          .mark_lowered = ResetPeakResidentSize(),
          .heap_bytes_at_start = MallocUsage()});
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.tools_peak_rss_bytes = 0;
}

StageMemory::~StageMemory() {
  if (!recording_.has_value()) {
    return;
  }
  // A mark that was not lowered still holds an earlier stage's peak. A tool's
  // figure starts from what the process held as it started it, which the
  // process's own peak already covers, so the larger of the two is the stage's.
  const std::optional<std::uint64_t> own =
      recording_->mark_lowered ? PeakResidentSize() : std::nullopt;
  const std::uint64_t heap_at_end = MallocUsage();
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  const std::optional<std::uint64_t> peak =
      own.has_value()
          ? std::optional{std::max(*own, state.tools_peak_rss_bytes)}
          : std::nullopt;
  state.stages.push_back(
      StagePeak{
          .name = std::move(recording_->stage),
          .peak_rss_bytes = peak,
          .heap_bytes_at_start = recording_->heap_bytes_at_start,
          .heap_bytes_at_end = heap_at_end});
}

void RecordBody(
    std::string_view body, std::string_view definition,
    std::vector<Artifact> artifacts) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  BodyRecord& record = BodyNamed(state, body);
  record.definition = definition;
  std::vector<Artifact>& left = record.artifacts;
  left.insert(
      left.end(), std::make_move_iterator(artifacts.begin()),
      std::make_move_iterator(artifacts.end()));
}

void RecordLowered(std::string_view body) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  BodyNamed(state, body).lowered = true;
}

void RecordCounts(
    std::string_view body, std::string_view form, std::vector<Count> counts) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  BodyNamed(state, body)
      .forms.push_back(
          FormCounts{.form = std::string(form), .counts = std::move(counts)});
}

void RecordDesignRootStart(std::vector<Count> counts) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.design_root_start = std::move(counts);
}

void RecordNestingDepth(
    std::string_view body, std::string_view form, std::uint64_t depth) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  BodyNamed(state, body)
      .depths.push_back(FormDepth{.form = std::string(form), .depth = depth});
}

void RecordChild(std::string command, ChildUsage usage) {
  if (!Enabled()) {
    return;
  }
  State& state = TheState();
  const std::scoped_lock lock(state.lock);
  state.tools_peak_rss_bytes =
      std::max(state.tools_peak_rss_bytes, usage.peak_rss_bytes);
  state.children.push_back(
      ChildRecord{.command = std::move(command), .usage = usage});
}

auto Write(const std::filesystem::path& path)
    -> std::expected<void, base::DiagMessage> {
  State& state = TheState();
  const std::scoped_lock lock(state.lock);

  nlohmann::ordered_json stages = nlohmann::ordered_json::array();
  for (const StagePeak& stage : state.stages) {
    nlohmann::ordered_json entry = {{"name", stage.name}};
    if (stage.peak_rss_bytes.has_value()) {
      entry["peak_rss_bytes"] = *stage.peak_rss_bytes;
    }
    entry["heap_bytes_at_start"] = stage.heap_bytes_at_start;
    entry["heap_bytes_at_end"] = stage.heap_bytes_at_end;
    stages.push_back(std::move(entry));
  }
  nlohmann::ordered_json bodies = nlohmann::ordered_json::array();
  for (const auto& [name, body] : state.bodies) {
    nlohmann::ordered_json artifacts = nlohmann::ordered_json::array();
    for (const Artifact& artifact : body.artifacts) {
      artifacts.push_back(
          {{"kind", KindName(artifact.kind)},
           {"name", artifact.name},
           {"bytes", artifact.bytes},
           {"made", artifact.made}});
    }
    nlohmann::ordered_json counts = nlohmann::ordered_json::object();
    for (const FormCounts& form : body.forms) {
      nlohmann::ordered_json held = nlohmann::ordered_json::object();
      for (const Count& count : form.counts) {
        held[count.kind] = count.held;
      }
      counts[form.form] = std::move(held);
    }
    nlohmann::ordered_json nesting_depth = nlohmann::ordered_json::object();
    for (const FormDepth& depth : body.depths) {
      nesting_depth[depth.form] = depth.depth;
    }
    bodies.push_back(
        {{"name", name},
         {"definition", body.definition},
         {"lowered", body.lowered},
         {"artifacts", std::move(artifacts)},
         {"counts", std::move(counts)},
         {"nesting_depth", std::move(nesting_depth)}});
  }
  nlohmann::ordered_json design_root_start = nlohmann::ordered_json::object();
  for (const Count& count : state.design_root_start) {
    design_root_start[count.kind] = count.held;
  }
  nlohmann::ordered_json work = nlohmann::ordered_json::object();
  for (const auto& [kind, count] : base::CountedWork()) {
    work[kind] = count;
  }
  nlohmann::ordered_json children = nlohmann::ordered_json::array();
  for (const ChildRecord& child : state.children) {
    children.push_back(
        {{"command", child.command},
         {"wall_us", child.usage.wall_us},
         {"cpu_us", child.usage.cpu_us}});
  }
  const nlohmann::ordered_json document = {
      {"width", state.width},
      {"design_cache", DesignCacheJson(state)},
      {"stages", std::move(stages)},
      {"bodies", std::move(bodies)},
      {"design_root_start", std::move(design_root_start)},
      {"work", std::move(work)},
      {"children", std::move(children)}};

  std::ofstream out(path);
  out << document.dump(2) << '\n';
  out.flush();
  if (!out) {
    return std::unexpected(
        base::DiagMessage("cannot write statistics to '{}'", path.string()));
  }
  return {};
}

}  // namespace lyra::statistics
