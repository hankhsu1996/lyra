#pragma once

#include <string>

#include "lyra/diag/diagnostic_renderer.hpp"
#include "lyra/diag/sink.hpp"

namespace lyra::diag {

// Every message is shown by `renderer`, about a piece of the source or about
// none, so one run's messages all take one form. This is where a piece of the
// source a message stands at is first read in the front end's terms.
auto RenderDiagnostic(
    const DiagnosticSink::Entry& entry, const DiagnosticRenderer& renderer)
    -> std::string;

auto RenderDiagnostics(
    const DiagnosticSink& sink, const DiagnosticRenderer& renderer)
    -> std::string;

}  // namespace lyra::diag
