#pragma once

#include <memory>
#include <string>
#include <string_view>

#include <slang/text/SourceManager.h>

#include "lyra/diag/diagnostic_renderer.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/source/span.hpp"

namespace lyra::frontend {

// slang showing a message of Lyra's the way it shows its own, so one run shows
// its reader every message the same way.
// The manager is slang's and has to outlive this.
class SlangDiagnosticRenderer final : public diag::DiagnosticRenderer {
 public:
  SlangDiagnosticRenderer(const slang::SourceManager& sources, bool use_color);

  [[nodiscard]] auto EmitDiagnostic(
      diag::DiagKind kind, source::Span span, std::string_view message) const
      -> std::string override;

 private:
  struct Printer;

  std::shared_ptr<Printer> printer_;
};

}  // namespace lyra::frontend
