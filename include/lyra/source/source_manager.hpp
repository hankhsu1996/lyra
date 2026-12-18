#pragma once

#include <cstdint>
#include <filesystem>
#include <optional>
#include <string>
#include <vector>

#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::source {

// Where a piece of the source is as a reader is told it: the file and line the
// text says it is on, which a line directive can move from where it was read
// (LRM 22.12), as clang's presumed location is.
struct PresumedLoc {
  std::string file;
  std::uint32_t line = 0;
  std::uint32_t column = 0;

  auto operator==(const PresumedLoc&) const -> bool = default;
};

// What may be asked about a piece of the source by something that only holds
// one. The front end keeps the text, the lines and what each macro expanded
// to, so it is the front end that answers; this is the shape of the question,
// for the layers that do not know which front end that is.
class SourceManager {
 public:
  SourceManager() = default;
  SourceManager(const SourceManager&) = default;
  auto operator=(const SourceManager&) -> SourceManager& = default;
  SourceManager(SourceManager&&) = default;
  auto operator=(SourceManager&&) -> SourceManager& = default;
  virtual ~SourceManager() = default;

  // The file, line and column `span` starts at, the file being what
  // `__FILE__` expands to there (LRM 22.13). Nothing where it is none.
  [[nodiscard]] virtual auto PresumedLocOf(Span span) const
      -> std::optional<PresumedLoc> = 0;
};

// Where a piece of one lowering's source is, for the layers past the front end
// that write what a running program says of itself (LRM 20.10).
class PresumedLocs {
 public:
  PresumedLocs(const SpanTable& spans, const SourceManager& sources)
      : spans_(&spans), sources_(&sources) {
  }

  [[nodiscard]] auto PresumedLocOf(SpanId id) const
      -> std::optional<PresumedLoc> {
    return sources_->PresumedLocOf(spans_->SpanOf(id));
  }

  // Every piece of the lowering's source, as the span table lists them.
  [[nodiscard]] auto Pieces() const -> std::vector<SpanId> {
    return spans_->Pieces();
  }

 private:
  const SpanTable* spans_;
  const SourceManager* sources_;
};

// What a build stating the source line of its code reads of one lowering, for
// a debugger, a profiler and a sanitizer's report: where each piece of source
// lies, and the directory a file named other than whole starts at, which a
// debugger reads such a file from (DWARF's `DW_AT_comp_dir`, clang's
// `-fdebug-compilation-dir`).
struct LineTables {
  const PresumedLocs* positions;
  std::filesystem::path compilation_directory;
};

}  // namespace lyra::source
