#include "lyra/paths/within.hpp"

#include <filesystem>

namespace lyra::paths {

auto IsWithin(const std::filesystem::path& dir, const std::filesystem::path& p)
    -> bool {
  const std::filesystem::path relative =
      p.lexically_normal().lexically_relative(dir.lexically_normal());
  return !relative.empty() && *relative.begin() != "..";
}

}  // namespace lyra::paths
