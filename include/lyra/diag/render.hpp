#pragma once

#include <cstdint>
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

// How many messages of each kind a run showed, which is what closes its
// account.
struct MessageCounts {
  std::uint32_t errors = 0;
  std::uint32_t warnings = 0;
  bool internal_errors = false;
};

auto CountsOf(const DiagnosticSink& sink) -> MessageCounts;

// What closes the account of a run that showed `counts`, once each message has
// been shown. It counts the warnings and errors, as clang closes a compile with
// its count, and asks the reader to report the compiler's own failure where
// one was shown.
auto RenderSummary(const MessageCounts& counts) -> std::string;

// The same for a run whose every message `sink` kept.
auto RenderSummary(const DiagnosticSink& sink) -> std::string;

}  // namespace lyra::diag
