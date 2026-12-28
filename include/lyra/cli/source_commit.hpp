#pragma once

#include <optional>
#include <string_view>

namespace lyra::cli {

// The commit the checkout this binary was built in was at, none where the build
// records none: a test's binary, or a source tree that is no checkout. The
// build of each binary defines it.
auto SourceCommit() -> std::optional<std::string_view>;

}  // namespace lyra::cli
