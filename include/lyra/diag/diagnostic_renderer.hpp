#pragma once

#include <string>
#include <string_view>

#include "lyra/diag/kind.hpp"
#include "lyra/source/span.hpp"

namespace lyra::diag {

// What shows a message as its reader sees it, which only the front end that
// read the text can do. How it looks, color included, is settled when the
// renderer is made, as clang's text renderer is handed its options.
class DiagnosticRenderer {
 public:
  DiagnosticRenderer() = default;
  DiagnosticRenderer(const DiagnosticRenderer&) = default;
  auto operator=(const DiagnosticRenderer&) -> DiagnosticRenderer& = default;
  DiagnosticRenderer(DiagnosticRenderer&&) = default;
  auto operator=(DiagnosticRenderer&&) -> DiagnosticRenderer& = default;
  virtual ~DiagnosticRenderer() = default;

  // A message as it is shown. One about a piece of the source says where that
  // is, shows the line it is on, and says how the text came to be there where
  // a macro or an included file put it; one about no span is the message
  // alone, in the same form.
  [[nodiscard]] virtual auto EmitDiagnostic(
      DiagKind kind, source::Span span, std::string_view message) const
      -> std::string = 0;
};

}  // namespace lyra::diag
