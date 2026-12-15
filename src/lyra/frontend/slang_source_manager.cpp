#include "lyra/frontend/slang_source_manager.hpp"

#include <cstdint>
#include <optional>

#include <slang/text/SourceLocation.h>
#include <slang/text/SourceManager.h>

#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span.hpp"

namespace lyra::frontend {

auto SlangSourceManager::PresumedLocOf(source::Span span) const
    -> std::optional<source::PresumedLoc> {
  const slang::SourceLocation written = UnpackedLocation(span.start);
  if (!written.valid()) {
    return std::nullopt;
  }
  const slang::SourceLocation in_a_file = sources_->getFileLoc(written);
  return source::PresumedLoc{
      .file = sources_->getPathForFileMacro(in_a_file),
      .line = static_cast<std::uint32_t>(sources_->getLineNumber(in_a_file)),
      .column =
          static_cast<std::uint32_t>(sources_->getColumnNumber(in_a_file))};
}

}  // namespace lyra::frontend
