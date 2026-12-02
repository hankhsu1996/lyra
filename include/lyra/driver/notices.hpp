#pragma once

#include <filesystem>
#include <span>
#include <string>
#include <vector>

#include "lyra/diag/diagnostic.hpp"

namespace lyra::driver {

// A library of a design whose declaration names files its notices are in,
// and those files in the order it names them.
struct LibraryNotices {
  std::string name;
  std::vector<std::filesystem::path> files;
};

// The notices a program built from a design carries, as `+lyra+licenses`
// prints them and a project carries them beside itself: the text of
// `runtime_notices`, the file the runtime Lyra ships states its own in, then
// each library's -- its name, then the files its declaration names -- in the
// order given, a blank line between any two. A file that cannot be read is
// reported.
auto ProgramNotices(
    const std::filesystem::path& runtime_notices,
    std::span<const LibraryNotices> libraries) -> diag::Result<std::string>;

}  // namespace lyra::driver
