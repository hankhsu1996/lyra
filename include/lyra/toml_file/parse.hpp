#pragma once

#include <expected>
#include <filesystem>
#include <string_view>
#include <toml.hpp>

namespace lyra::toml_file {

// The table `text`, what the file at `path` holds, states, or why it is not
// TOML. A malformed file is its author's to mend, so it comes back as an answer
// the caller reports.
auto Parse(std::string_view text, const std::filesystem::path& path)
    -> std::expected<toml::table, toml::parse_error>;

}  // namespace lyra::toml_file
