#pragma once

#include <cstdint>
#include <string>

namespace lyra::diag {

// How many messages of each kind a run told its reader, as each was told: a
// warning made an error is an error here.
struct MessageCounts {
  std::uint32_t errors = 0;
  std::uint32_t warnings = 0;
  // Whether any of the errors was the compiler's own failure, which a run
  // answers with a different exit status than a design it refused.
  bool internal_errors = false;
};

// What closes the account of a run that told `counts`, once each message has
// been shown. It counts the warnings and errors, as clang closes a compile with
// its count, and asks the reader to report the compiler's own failure where
// one was shown.
auto RenderSummary(const MessageCounts& counts) -> std::string;

}  // namespace lyra::diag
