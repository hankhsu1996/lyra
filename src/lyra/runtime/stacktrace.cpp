#include "lyra/runtime/stacktrace.hpp"

#include <format>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

auto Stacktrace(const value::String& scope, base::SourceLocation at)
    -> value::String {
  return value::String::FromLiteralText(
      std::format("{} at {}", scope.View(), SourceLocationText(at)));
}

}  // namespace lyra::runtime
