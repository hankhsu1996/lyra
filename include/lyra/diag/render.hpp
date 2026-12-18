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

// What closes the account of everything `sink` kept, once each message has been
// shown. It counts the warnings and errors, as clang closes a compile with its
// count, and asks the reader to report the compiler's own failure where one was
// kept.
auto RenderSummary(const DiagnosticSink& sink) -> std::string;

}  // namespace lyra::diag
