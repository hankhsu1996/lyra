#pragma once

#include <optional>

#include <slang/text/SourceManager.h>

#include "lyra/source/source_manager.hpp"
#include "lyra/source/span.hpp"

namespace lyra::frontend {

// slang answering where a span of the source it read is in a file. The
// manager is slang's and has to outlive this.
class SlangSourceManager final : public source::SourceManager {
 public:
  explicit SlangSourceManager(const slang::SourceManager& sources)
      : sources_(&sources) {
  }

  [[nodiscard]] auto PresumedLocOf(source::Span span) const
      -> std::optional<source::PresumedLoc> override;

 private:
  const slang::SourceManager* sources_;
};

}  // namespace lyra::frontend
