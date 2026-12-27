#include "lyra/toml_file/parse.hpp"

#include <expected>
#include <filesystem>
#include <string_view>
#include <toml.hpp>

namespace lyra::toml_file {

auto Parse(std::string_view text, const std::filesystem::path& path)
    -> std::expected<toml::table, toml::parse_error> {
  try {
    return toml::parse(text, path.string());
  } catch (const toml::parse_error& malformed) {
    return std::unexpected(malformed);
  }
}

}  // namespace lyra::toml_file
