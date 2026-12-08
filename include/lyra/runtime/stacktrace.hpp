#pragma once

#include "lyra/base/source_location.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

// LRM 20.17.2 $stacktrace, whose content the standard leaves to the tool. It
// describes the frame the call is made in, as a panic names the place it was
// raised: `scope`, the hierarchical name of the scope the call is written in,
// then "at" and `at`, where the call is written.
auto Stacktrace(const value::String& scope, base::SourceLocation at)
    -> value::String;

}  // namespace lyra::runtime
