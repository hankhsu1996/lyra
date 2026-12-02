#include "lyra/cli/manifest.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <format>
#include <map>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <toml.hpp>
#include <utility>
#include <vector>

#include <slang/text/SourceLocation.h>
#include <slang/text/SourceManager.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/cli/lock_file.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/frontend/load.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/ports/port.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/simple_identifier.hpp"

namespace lyra::cli {

namespace {

namespace fs = std::filesystem;

constexpr std::string_view kManifestFileName = "lyra.toml";

// Keys naming a property of one invocation or one machine, each with the
// option that says it. They are refused with the rule rather than as
// unrecognized, because whoever wrote one had a coherent idea and needs to
// hear why this file is not its home.
struct InvocationKey {
  std::string_view key;
  std::string_view option;
};

constexpr std::array<InvocationKey, 18> kInvocationKeys = {{
    {.key = "out", .option = "--out"},
    {.key = "backend", .option = "--backend"},
    {.key = "optimization", .option = "-O"},
    {.key = "lto", .option = "--lto"},
    {.key = "sanitize", .option = "--sanitize"},
    {.key = "cxx", .option = "--cxx"},
    {.key = "format", .option = "--format"},
    {.key = "no_pch", .option = "--no-pch"},
    {.key = "rebuild", .option = "--rebuild"},
    {.key = "cache_dir", .option = "--cache-dir"},
    {.key = "ports", .option = "--ports"},
    {.key = "locked", .option = "--locked"},
    {.key = "color", .option = "--color"},
    {.key = "no_color", .option = "--no-color"},
    {.key = "jobs", .option = "--jobs"},
    {.key = "time_trace", .option = "--time-trace"},
    {.key = "time_trace_granularity", .option = "--time-trace-granularity"},
    {.key = "stats_file", .option = "--stats-file"},
}};

auto Contains(std::span<const std::string_view> names, std::string_view name)
    -> bool {
  return std::ranges::find(names, name) != names.end();
}

// The option standing for `key`, where it names a property of one invocation.
auto InvocationOption(std::string_view key) -> std::optional<std::string_view> {
  const auto* const found =
      std::ranges::find(kInvocationKeys, key, &InvocationKey::key);
  if (found == kInvocationKeys.end()) {
    return std::nullopt;
  }
  return found->option;
}

// One declaration's text, as the source manager holds it, so a place in it is
// shown the way a place in the design is: by file, line and column, with the
// line under it.
class ManifestText {
 public:
  ManifestText(fs::path path, slang::SourceBuffer buffer)
      : path_(std::move(path)), buffer_(buffer) {
    std::string_view text = buffer.data;
    // The source manager ends every buffer with a terminating zero, which is
    // no part of the file.
    if (text.ends_with('\0')) {
      text.remove_suffix(1);
    }
    text_ = text;
    line_starts_.push_back(0);
    for (std::size_t at = 0; at < text_.size(); ++at) {
      if (text_[at] == '\n') {
        line_starts_.push_back(at + 1);
      }
    }
  }

  [[nodiscard]] auto Path() const -> const fs::path& {
    return path_;
  }

  [[nodiscard]] auto Text() const -> std::string_view {
    return text_;
  }

  // The piece of this text the parser placed a node or a key at.
  [[nodiscard]] auto SpanOf(const toml::source_region& region) const
      -> diag::SourceSpan {
    const slang::SourceLocation begin = LocationOf(region.begin);
    const slang::SourceLocation end = LocationOf(region.end);
    if (!begin.valid()) {
      return {};
    }
    return frontend::SpanOf(
        slang::SourceRange{begin, end.valid() ? end : begin});
  }

 private:
  // The parser counts lines and columns from one, and a column in characters
  // rather than bytes; a position it could not place is no location.
  [[nodiscard]] auto LocationOf(const toml::source_position& position) const
      -> slang::SourceLocation {
    if (!position || position.line > line_starts_.size()) {
      return {};
    }
    std::size_t at = line_starts_[position.line - 1];
    for (toml::source_index column = 1;
         column < position.column && at < text_.size(); ++column) {
      ++at;
      while (at < text_.size() &&
             (static_cast<unsigned char>(text_[at]) & 0xC0U) == 0x80U) {
        ++at;
      }
    }
    return slang::SourceLocation{buffer_.id, at};
  }

  fs::path path_;
  slang::SourceBuffer buffer_;
  std::string_view text_;
  std::vector<std::size_t> line_starts_;
};

template <typename... Args>
auto Refusal(
    diag::SourceSpan at, base::DiagFormatFor<Args...> format, Args&&... args)
    -> diag::Diagnostic {
  return diag::Make(
      at, diag::DiagCode::kHostInvalidManifest, format,
      std::forward<Args>(args)...);
}

template <typename... Args>
auto Refusal(
    const ManifestText& file, const toml::source_region& at,
    base::DiagFormatFor<Args...> format, Args&&... args) -> diag::Diagnostic {
  return Refusal(file.SpanOf(at), format, std::forward<Args>(args)...);
}

template <typename... Args>
auto Fail(
    const ManifestText& file, const toml::source_region& at,
    base::DiagFormatFor<Args...> format, Args&&... args)
    -> std::unexpected<diag::Diagnostic> {
  return std::unexpected(
      Refusal(file, at, format, std::forward<Args>(args)...));
}

auto CheckKeys(
    const ManifestText& file, std::string_view table, const toml::table& node,
    std::span<const std::string_view> known) -> diag::Result<void> {
  for (const auto& entry : node) {
    const std::string_view name = entry.first.str();
    if (Contains(known, name)) {
      continue;
    }
    if (const auto option = InvocationOption(name)) {
      return std::unexpected(
          Refusal(
              file, entry.first.source(),
              "'[{}] {}' names a property of one invocation or one machine, "
              "not of what the file declares",
              table, name)
              .WithNote("pass '{}' on the command line instead", *option));
    }
    return Fail(
        file, entry.first.source(), "'[{}] {}' is not a recognized key", table,
        name);
  }
  return {};
}

auto ReadStrings(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<std::string>& out) -> diag::Result<void> {
  if (node == nullptr) {
    return {};
  }
  const auto* array = node->as_array();
  if (array == nullptr) {
    return Fail(file, node->source(), "'{}' is not an array of strings", where);
  }
  for (const auto& element : *array) {
    const auto* text = element.as_string();
    if (text == nullptr) {
      return Fail(
          file, element.source(), "'{}' is not an array of strings", where);
    }
    out.emplace_back(text->get());
  }
  return {};
}

// A path is resolved here rather than where it is used, because the base is the
// declaring file's directory and nothing downstream knows it. An entry that is
// already absolute is kept as written. A pattern is refused with `instead`,
// which says how the key names what a pattern would have.
auto ReadPathsWithAdvice(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<std::string>& out, std::string_view instead)
    -> diag::Result<void> {
  std::vector<std::string> written;
  if (auto read = ReadStrings(file, where, node, written); !read) {
    return std::unexpected(std::move(read.error()));
  }
  const fs::path base = file.Path().parent_path();
  for (std::size_t i = 0; i < written.size(); ++i) {
    const std::string& entry = written[i];
    // A pattern names whatever the filesystem happens to hold, which also
    // leaves source order undefined, and source order is significant.
    if (entry.find_first_of("*?[") != std::string::npos ||
        entry.find("...") != std::string::npos) {
      return std::unexpected(
          Refusal(
              file, (*node->as_array())[i].source(),
              "'{}' names '{}', which is a pattern; which files it reads, and "
              "in what order, would be whatever the filesystem holds",
              where, entry)
              .WithNote("{}", instead));
    }
    out.push_back((base / entry).lexically_normal().string());
  }
  return {};
}

auto ReadPaths(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<std::string>& out) -> diag::Result<void> {
  return ReadPathsWithAdvice(file, where, node, out, "list each path");
}

// The source files, where a cell a pattern would have reached is found by name
// instead.
auto ReadSourceFiles(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::vector<std::string>& out) -> diag::Result<void> {
  return ReadPathsWithAdvice(
      file, where, node, out,
      "list the files, and find a cell by name with 'searchdir' and "
      "'searchext'");
}

auto ReadString(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::optional<std::string>& out) -> diag::Result<void> {
  if (node == nullptr) {
    return {};
  }
  const auto* text = node->as_string();
  if (text == nullptr) {
    return Fail(file, node->source(), "'{}' is not a string", where);
  }
  out = text->get();
  return {};
}

auto ReadBool(
    const ManifestText& file, std::string_view where, const toml::node* node,
    std::optional<bool>& out) -> diag::Result<void> {
  if (node == nullptr) {
    return {};
  }
  const auto* flag = node->as_boolean();
  if (flag == nullptr) {
    return Fail(file, node->source(), "'{}' is neither true nor false", where);
  }
  out = flag->get();
  return {};
}

auto ReadAssertionPolicy(
    const ManifestText& file, const toml::node* node,
    std::optional<support::AssertionPolicy>& out) -> diag::Result<void> {
  std::optional<std::string> spelled;
  if (auto read = ReadString(file, "[compile] assertions", node, spelled);
      !read) {
    return std::unexpected(std::move(read.error()));
  }
  if (!spelled) {
    return {};
  }
  if (*spelled == "check") {
    out = support::AssertionPolicy::kCheck;
    return {};
  }
  if (*spelled == "skip") {
    out = support::AssertionPolicy::kSkip;
    return {};
  }
  return Fail(
      file, node->source(),
      "'{}' given to '[compile] assertions' is neither 'check' nor 'skip'",
      *spelled);
}

struct SourceSetField {
  std::string_view key;
  diag::Result<void> (*read)(
      const ManifestText&, std::string_view, const toml::node*,
      std::vector<std::string>&);
  std::vector<std::string> SourceSet::* member;
};

constexpr std::array<SourceSetField, 9> kSourceSetFields = {
    {{.key = "files", .read = ReadSourceFiles, .member = &SourceSet::files},
     {.key = "incdir", .read = ReadPaths, .member = &SourceSet::incdir},
     {.key = "defines", .read = ReadStrings, .member = &SourceSet::defines},
     {.key = "undefines", .read = ReadStrings, .member = &SourceSet::undefines},
     {.key = "searchdir", .read = ReadPaths, .member = &SourceSet::searchdir},
     {.key = "searchext", .read = ReadStrings, .member = &SourceSet::searchext},
     {.key = "dpi", .read = ReadPaths, .member = &SourceSet::dpi},
     {.key = "dpi_defines",
      .read = ReadStrings,
      .member = &SourceSet::dpi_defines},
     {.key = "dpi_incdir",
      .read = ReadPaths,
      .member = &SourceSet::dpi_incdir}}};

// A table that holds a source set takes the set's keys beside its own.
auto ReadSourceSet(
    const ManifestText& file, std::string_view table_name,
    const toml::table& table, std::span<const std::string_view> own_keys,
    SourceSet& out) -> diag::Result<void> {
  std::vector<std::string_view> known(own_keys.begin(), own_keys.end());
  for (const SourceSetField& field : kSourceSetFields) {
    known.push_back(field.key);
  }
  if (auto ok = CheckKeys(file, table_name, table, known); !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  for (const SourceSetField& field : kSourceSetFields) {
    if (auto ok = field.read(
            file, std::format("[{}] {}", table_name, field.key),
            table.get(field.key), out.*field.member);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }
  return {};
}

auto ReadLibrary(
    const ManifestText& file, const toml::table& table, DeclaredLibrary& out)
    -> diag::Result<void> {
  static constexpr std::array<std::string_view, 3> kKeys = {
      "name", "export_incdir", "license_files"};
  if (auto ok = ReadSourceSet(file, "library", table, kKeys, out.sources);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok = ReadPaths(
          file, "[library] export_incdir", table.get("export_incdir"),
          out.export_incdir);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok = ReadPaths(
          file, "[library] license_files", table.get("license_files"),
          out.license_files);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  std::optional<std::string> name;
  if (auto ok = ReadString(file, "[library] name", table.get("name"), name);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  out.name = name.value_or("");
  return {};
}

auto ReadDesign(
    const ManifestText& file, const toml::table& table, DeclaredDesign& out)
    -> diag::Result<void> {
  static constexpr std::array<std::string_view, 2> kKeys = {"top", "params"};
  if (auto ok = ReadSourceSet(file, "design", table, kKeys, out.sources); !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok = ReadStrings(file, "[design] top", table.get("top"), out.top);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  if (auto ok =
          ReadStrings(file, "[design] params", table.get("params"), out.params);
      !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  return {};
}

// Each entry names a library and how its declaration is found: the directory
// it is in, or a release of a library Lyra supports. They are handed back in
// the order the file writes them, which the parser does not keep: it holds a
// table sorted by key.
auto ReadDependencies(
    const ManifestText& file, const toml::table& table,
    std::vector<DeclaredDependency>& out) -> diag::Result<void> {
  struct Written {
    toml::source_position at;
    DeclaredDependency dependency;
  };
  std::vector<Written> written;
  for (const auto& entry : table) {
    const std::string name{entry.first.str()};
    // A library's name is an identifier (LRM 33.3.1).
    if (!support::IsSimpleIdentifier(name)) {
      return Fail(
          file, entry.first.source(),
          "'[dependencies] {}' is not an identifier, which a library's name "
          "has to be",
          name);
    }
    const auto* spec = entry.second.as_table();
    if (spec == nullptr) {
      return std::unexpected(
          Refusal(
              file, entry.second.source(),
              "'[dependencies] {}' is not a table saying where the library is "
              "declared",
              name)
              .WithNote(
                  "write it as '{}'",
                  std::format("{} = {{ path = \"../{}\" }}", name, name)));
    }
    static constexpr std::array<std::string_view, 2> kKeys = {
        "path", "version"};
    const std::string table_name = std::format("dependencies.{}", name);
    if (auto ok = CheckKeys(file, table_name, *spec, kKeys); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    std::optional<std::string> directory;
    if (auto ok = ReadString(
            file, std::format("[{}] path", table_name), spec->get("path"),
            directory);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    std::optional<std::string> version;
    if (auto ok = ReadString(
            file, std::format("[{}] version", table_name), spec->get("version"),
            version);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    // A library of the project's own is found where it lies; a release of a
    // supported one is found by its version. Naming both, or neither, says
    // nothing a build could follow.
    if (directory.has_value() == version.has_value()) {
      return Fail(
          file, entry.first.source(),
          "'[{}]' has to name either a 'path', the directory declaring a "
          "library of the project's own, or a 'version' of a library Lyra "
          "supports",
          table_name);
    }
    const DependencySource source =
        directory ? DependencySource{LocalLibrary{
                        .manifest = (file.Path().parent_path() / *directory /
                                     kManifestFileName)
                                        .lexically_normal()}}
                  : DependencySource{SupportedLibrary{.version = *version}};
    written.push_back(
        {.at = entry.second.source().begin,
         .dependency = {
             .name = name,
             .source = source,
             .declared_at = file.SpanOf(entry.first.source())}});
  }
  std::ranges::sort(written, {}, [](const Written& entry) {
    return std::pair{entry.at.line, entry.at.column};
  });
  for (Written& entry : written) {
    out.push_back(std::move(entry.dependency));
  }
  return {};
}

auto LoadManifest(const fs::path& path, slang::SourceManager& sources)
    -> diag::Result<Manifest>;

auto Spelled(const std::optional<std::string>& setting) -> std::string {
  return setting ? std::format("'{}'", *setting) : "none";
}

// The libraries a build reaches, gathered by following each declaration's
// dependencies, a library's own before the library. A supported library is
// taken from a port: the one the lock found records for the version asked for,
// else the latest of that version the store holds.
class ReachedLibraries {
 public:
  ReachedLibraries(
      const Manifest& root, slang::SourceManager& sources,
      const BuildReading& reading, const PortStoreChoice& ports,
      fs::path lock_path, const LockFile& lock)
      : sources_(&sources),
        reading_(&reading),
        ports_(&ports),
        lock_path_(std::move(lock_path)),
        lock_(&lock) {
    declared_by_.emplace(
        root.library.name,
        FoundDeclaration{
            .file = Canonical(root.path),
            .shown =
                std::format("the library declared by '{}'", root.path.string()),
            .port = std::nullopt});
  }

  auto Follow(const Manifest& from) -> diag::Result<void> {
    following_.push_back(from.library.name);
    for (const DeclaredDependency& dependency : from.dependencies) {
      if (auto ok = Reach(dependency); !ok) {
        return std::unexpected(std::move(ok.error()));
      }
    }
    following_.pop_back();
    return {};
  }

  auto Take() -> std::vector<Manifest> {
    return std::move(reached_);
  }

  // What the lock states once this build is resolved: each port taken, in the
  // order of its library's name.
  [[nodiscard]] auto Lock() const -> LockFile {
    LockFile lock;
    for (const FoundDeclaration& found : std::views::values(declared_by_)) {
      if (found.port) {
        lock.libraries.push_back(*found.port);
      }
    }
    return lock;
  }

 private:
  // A library's declaration as the build found it: its file, how a message
  // shows where it came from, and the port it is part of where it is one.
  struct FoundDeclaration {
    fs::path file;
    std::string shown;
    std::optional<ports::PortMetadata> port;
  };

  static auto Canonical(const fs::path& path) -> fs::path {
    std::error_code ec;
    fs::path canonical = fs::weakly_canonical(path, ec);
    return ec ? path : canonical;
  }

  // Every refusal is placed at the entry of the depending file that names the
  // dependency, which is where the build reached it from.
  auto Reach(const DeclaredDependency& dependency) -> diag::Result<void> {
    const diag::SourceSpan at = dependency.declared_at;
    auto found = std::visit(
        Overloaded{
            [&](const LocalLibrary& local) -> diag::Result<FoundDeclaration> {
              return FoundDeclaration{
                  .file = local.manifest,
                  .shown = std::format(
                      "the library declared by '{}'", local.manifest.string()),
                  .port = std::nullopt};
            },
            [&](const SupportedLibrary& supported) {
              return TakePort(dependency, supported);
            }},
        dependency.source);
    if (!found) {
      return std::unexpected(std::move(found.error()));
    }
    const fs::path manifest = found->file;
    const fs::path file = Canonical(manifest);
    if (const auto met = declared_by_.find(dependency.name);
        met != declared_by_.end()) {
      if (met->second.file != file) {
        return std::unexpected(Refusal(
            at,
            "'[dependencies] {}' names {}, and the build already holds a "
            "library of that name, {}",
            dependency.name, found->shown, met->second.shown));
      }
      if (const auto loop = std::ranges::find(following_, dependency.name);
          loop != following_.end()) {
        std::string chain;
        for (auto link = loop; link != following_.end(); ++link) {
          chain += *link + " -> ";
        }
        return std::unexpected(Refusal(
            at, "'[dependencies] {}' makes a library depend on itself ({}{})",
            dependency.name, chain, dependency.name));
      }
      return {};
    }

    std::error_code ec;
    if (!fs::exists(manifest, ec)) {
      return std::unexpected(Refusal(
          at, "'[dependencies] {}' names '{}', which does not exist",
          dependency.name, manifest.string()));
    }
    auto loaded = LoadManifest(manifest, *sources_);
    if (!loaded) {
      return std::unexpected(std::move(loaded.error()));
    }
    if (loaded->library.name != dependency.name) {
      return std::unexpected(Refusal(
          at, "'[dependencies] {}' names '{}', which declares library '{}'",
          dependency.name, manifest.string(), loaded->library.name));
    }
    if (auto ok = CheckReadableInTheBuild(*loaded, at); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    declared_by_.emplace(
        dependency.name, FoundDeclaration{
                             .file = file,
                             .shown = std::move(found->shown),
                             .port = std::move(found->port)});
    if (auto ok = Follow(*loaded); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    reached_.push_back(*std::move(loaded));
    return {};
  }

  // The front end reads one build under one language version and one default
  // time scale. A library leaving either unstated makes no claim on it, and is
  // read under the build's.
  [[nodiscard]] auto CheckReadableInTheBuild(
      const Manifest& library, diag::SourceSpan at) const
      -> diag::Result<void> {
    if (library.language_version &&
        library.language_version != reading_->language_version) {
      return std::unexpected(Refusal(
          at,
          "'[compile] std' is {} for library '{}', and the build is read under "
          "{}; reading the libraries of one build under different language "
          "versions is not yet supported",
          Spelled(library.language_version), library.library.name,
          Spelled(reading_->language_version)));
    }
    if (library.timescale && library.timescale != reading_->timescale) {
      return std::unexpected(Refusal(
          at,
          "'[compile] timescale' is {} for library '{}', and the build is read "
          "under {}; giving the libraries of one build different default time "
          "scales is not yet supported",
          Spelled(library.timescale), library.library.name,
          Spelled(reading_->timescale)));
    }
    return {};
  }

  // The port a supported library is taken from, checked against what it was
  // prepared with and against what the lock recorded of it.
  auto TakePort(
      const DeclaredDependency& dependency, const SupportedLibrary& supported)
      -> diag::Result<FoundDeclaration> {
    const diag::SourceSpan at = dependency.declared_at;
    if (const auto met = declared_by_.find(dependency.name);
        met != declared_by_.end() && met->second.port &&
        met->second.port->identity.version == supported.version) {
      return met->second;
    }
    auto store = Store(at);
    if (!store) {
      return std::unexpected(std::move(store.error()));
    }
    const ports::PortMetadata* locked = lock_->Find(dependency.name);
    if (locked != nullptr && locked->identity.version != supported.version) {
      locked = nullptr;
    }
    ports::PortIdentity port;
    if (locked != nullptr) {
      port = locked->identity;
    } else {
      const std::vector<std::int64_t> held =
          ports::PortVersionsIn(*store, dependency.name, supported.version);
      if (held.empty()) {
        return std::unexpected(Refusal(
            at,
            "'[dependencies] {}' asks for version '{}', and '{}' holds no "
            "port of it",
            dependency.name, supported.version, store->string()));
      }
      port = {
          .name = dependency.name,
          .version = supported.version,
          .port_version = held.back()};
    }
    const std::string shown = std::format(
        "port {} of {} {}", port.port_version, port.name, port.version);
    auto prepared = ports::VerifiedPort(*store, port);
    if (!prepared) {
      if (locked != nullptr) {
        return std::unexpected(Refusal(
            at, "'{}' records {}, which cannot be taken from '{}' ({})",
            lock_path_.string(), shown, store->string(), prepared.error()));
      }
      return std::unexpected(Refusal(
          at, "'[dependencies] {}' cannot be taken from {} ({})",
          dependency.name, shown, prepared.error()));
    }
    if (locked != nullptr && locked->digest != prepared->metadata.digest) {
      return std::unexpected(Refusal(
          at,
          "'{}' records {} with the digest {}, and the port this build would "
          "take has {}",
          lock_path_.string(), shown, locked->digest,
          prepared->metadata.digest));
    }
    return FoundDeclaration{
        .file = prepared->root / kManifestFileName,
        .shown = std::format("{} as Lyra prepares it", shown),
        .port = std::move(prepared->metadata)};
  }

  // The store a port is taken from, found once, as an absolute path so the
  // declarations read from it name their files absolutely.
  auto Store(diag::SourceSpan at) -> diag::Result<fs::path> {
    if (store_) {
      return *store_;
    }
    fs::path store;
    if (ports_->given) {
      store = *ports_->given;
    } else {
      auto shipped = driver::ResolveShippedPortStore(ports_->binary_path);
      if (!shipped) {
        return std::unexpected(diag::PlacedAt(std::move(shipped.error()), at));
      }
      store = *std::move(shipped);
    }
    std::error_code ec;
    fs::path absolute = fs::absolute(store, ec);
    store_ = ec ? store : absolute.lexically_normal();
    return *store_;
  }

  slang::SourceManager* sources_;
  const BuildReading* reading_;
  const PortStoreChoice* ports_;
  fs::path lock_path_;
  const LockFile* lock_;
  std::optional<fs::path> store_;
  std::vector<Manifest> reached_;
  std::map<std::string, FoundDeclaration> declared_by_;
  std::vector<std::string> following_;
};

auto LoadManifest(const fs::path& path, slang::SourceManager& sources)
    -> diag::Result<Manifest> {
  // Read through the source manager that shows every diagnostic, so a refusal
  // of this file is shown at its place in it.
  auto buffer = sources.readSource(path);
  if (!buffer) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidManifest, "cannot read '{}' ({})",
        path.string(), buffer.error().message());
  }
  const ManifestText file(path, *buffer);
  const toml::parse_result parsed = toml::parse(file.Text(), path.string());
  if (!parsed) {
    return Fail(
        file, parsed.error().source(), "this text is not valid TOML ({})",
        parsed.error().description());
  }

  const toml::table& root = parsed.table();
  static constexpr std::array<std::string_view, 4> kTables = {
      "library", "design", "dependencies", "compile"};
  for (const auto& entry : root) {
    const std::string_view name = entry.first.str();
    if (!Contains(kTables, name)) {
      if (const auto option = InvocationOption(name)) {
        return std::unexpected(
            Refusal(
                file, entry.first.source(),
                "'{}' names a property of one invocation or one machine, not "
                "of what the file declares",
                name)
                .WithNote("pass '{}' on the command line instead", *option));
      }
      return Fail(
          file, entry.first.source(), "'[{}]' is not a recognized table", name);
    }
    if (entry.second.as_table() == nullptr) {
      return Fail(file, entry.second.source(), "'{}' is not a table", name);
    }
  }

  Manifest manifest;
  manifest.path = path;
  const auto* library = root.get_as<toml::table>("library");
  if (library != nullptr) {
    if (auto ok = ReadLibrary(file, *library, manifest.library); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  if (const auto* design = root.get_as<toml::table>("design");
      design != nullptr) {
    if (auto ok = ReadDesign(file, *design, manifest.design); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  if (const auto* dependencies = root.get_as<toml::table>("dependencies");
      dependencies != nullptr) {
    if (auto ok = ReadDependencies(file, *dependencies, manifest.dependencies);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  if (const auto* compile = root.get_as<toml::table>("compile");
      compile != nullptr) {
    static constexpr std::array<std::string_view, 5> kKeys = {
        "std", "timescale", "single_unit", "assertions",
        "coalesce_comb_updates"};
    if (auto ok = CheckKeys(file, "compile", *compile, kKeys); !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadString(
            file, "[compile] std", compile->get("std"),
            manifest.language_version);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadString(
            file, "[compile] timescale", compile->get("timescale"),
            manifest.timescale);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadBool(
            file, "[compile] single_unit", compile->get("single_unit"),
            manifest.single_unit);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadAssertionPolicy(
            file, compile->get("assertions"), manifest.assertions);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
    if (auto ok = ReadBool(
            file, "[compile] coalesce_comb_updates",
            compile->get("coalesce_comb_updates"),
            manifest.coalesce_comb_updates);
        !ok) {
      return std::unexpected(std::move(ok.error()));
    }
  }

  // Checked last, so a misspelled table or key is reported as the mistake it is
  // rather than as a missing name. A file with no name is the shape this one is
  // not: a bag of options, which the command line already carries better. With
  // no library table there is nothing in the file to point at.
  if (library == nullptr) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidManifest,
        "'{}' has no '[library]' table, and a library has to say what it is "
        "called",
        path.string());
  }
  if (manifest.library.name.empty()) {
    return Fail(
        file, library->source(),
        "'[library]' has no name, and a library has to say what it is called");
  }
  // A library's name is an identifier (LRM 33.3.1).
  if (!support::IsSimpleIdentifier(manifest.library.name)) {
    return Fail(
        file, library->get("name")->source(),
        "library name '{}' is not an identifier, which a library's name has to "
        "be",
        manifest.library.name);
  }

  return manifest;
}

}  // namespace

auto FindManifest(const fs::path& start) -> ManifestSearch {
  std::error_code ec;
  fs::path dir = fs::absolute(start, ec);
  if (ec) {
    dir = start;
  }
  dir = dir.lexically_normal();
  const fs::path started = dir;
  while (true) {
    if (fs::exists(dir / kManifestFileName, ec)) {
      return ManifestFound{.path = dir / kManifestFileName};
    }
    // A repository boundary ends the search: a declaration above a repository's
    // root belongs to whatever contains that repository.
    if (fs::exists(dir / ".git", ec)) {
      return ManifestAbsent{.started = started, .stopped = dir};
    }
    const fs::path parent = dir.parent_path();
    if (parent.empty() || parent == dir) {
      return ManifestAbsent{.started = started, .stopped = dir};
    }
    dir = parent;
  }
}

auto LoadDeclarations(
    const fs::path& path, slang::SourceManager& sources,
    const BuildReading& given, const PortStoreChoice& ports)
    -> diag::Result<Declarations> {
  // Read from its directory as that lies, however the command named it, so
  // every path it and the libraries it reaches name is spelled from the root
  // directory as the front end spells each file it opens, which a compiler's
  // prefix map compares as text. The file itself is not followed: a manifest
  // linked from elsewhere still declares paths from where the link is.
  std::error_code ec;
  const fs::path dir_lies_at =
      fs::weakly_canonical(fs::absolute(path, ec).parent_path(), ec);
  const fs::path manifest = ec ? path : dir_lies_at / path.filename();
  auto root = LoadManifest(manifest, sources);
  if (!root) {
    return std::unexpected(std::move(root.error()));
  }
  fs::path lock_path = manifest.parent_path() / kLockFileName;
  auto lock = ReadLockFile(lock_path);
  if (!lock) {
    return std::unexpected(std::move(lock.error()));
  }
  BuildReading reading{
      .language_version =
          given.language_version.value_or(root->language_version.value_or(
              std::string(frontend::kDefaultLanguageVersion))),
      .timescale = given.timescale ? given.timescale : root->timescale};
  ReachedLibraries reached(*root, sources, reading, ports, lock_path, *lock);
  if (auto ok = reached.Follow(*root); !ok) {
    return std::unexpected(std::move(ok.error()));
  }
  // A missing lock records nothing, so a project that takes no supported
  // library is never given one.
  LockFile resolved = reached.Lock();
  const bool unchanged = *lock == resolved;
  return Declarations{
      .dependencies = reached.Take(),
      .root = *std::move(root),
      .reading = std::move(reading),
      .lock_path = std::move(lock_path),
      .lock_update = unchanged ? std::nullopt
                               : std::optional<LockFile>{std::move(resolved)}};
}

}  // namespace lyra::cli
