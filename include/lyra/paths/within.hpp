#pragma once

#include <filesystem>

namespace lyra::paths {

// Whether `p` names `dir` or something under it, by their spelling alone: a
// path through a link is under the directory it is spelled through.
auto IsWithin(const std::filesystem::path& dir, const std::filesystem::path& p)
    -> bool;

}  // namespace lyra::paths
