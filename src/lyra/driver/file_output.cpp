#include "lyra/driver/file_output.hpp"

#include <cstddef>
#include <expected>
#include <filesystem>
#include <fstream>
#include <ios>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>

#include "lyra/base/diag_message.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"

namespace lyra::driver {

namespace {

auto ReadContent(const std::filesystem::path& path)
    -> std::expected<std::string, base::DiagMessage> {
  std::ifstream in(path, std::ios::binary | std::ios::ate);
  if (!in) {
    return std::unexpected(
        base::DiagMessage("cannot read '{}'", path.string()));
  }
  const auto size = static_cast<std::streamsize>(in.tellg());
  if (size <= 0) {
    return std::string{};
  }
  std::string content(static_cast<std::size_t>(size), '\0');
  in.seekg(0);
  in.read(content.data(), size);
  if (!in) {
    return std::unexpected(
        base::DiagMessage("cannot read '{}'", path.string()));
  }
  return content;
}

// Whether the file already holds exactly these bytes. A file that cannot be
// read answers no, which is the answer that writes it.
auto AlreadyHolds(const std::filesystem::path& path, std::string_view content)
    -> bool {
  auto existing = ReadContent(path);
  return existing.has_value() && *existing == content;
}

}  // namespace

auto ReadFile(const std::filesystem::path& path) -> diag::Result<std::string> {
  auto content = ReadContent(path);
  if (!content) {
    return diag::Fail(diag::DiagCode::kHostIoError, std::move(content.error()));
  }
  return *std::move(content);
}

auto WriteFile(const std::filesystem::path& path, std::string_view content)
    -> diag::Result<void> {
  if (AlreadyHolds(path, content)) {
    return {};
  }
  std::error_code ec;
  std::filesystem::create_directories(path.parent_path(), ec);
  if (ec) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot create '{}' ({})",
        path.parent_path().string(), ec.message());
  }
  std::ofstream out(path, std::ios::binary);
  out << content;
  out.flush();
  if (!out) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot write '{}'", path.string());
  }
  return {};
}

auto CopyFile(
    const std::filesystem::path& from, const std::filesystem::path& to)
    -> diag::Result<void> {
  auto content = ReadFile(from);
  if (!content) {
    return std::unexpected(std::move(content.error()));
  }
  return WriteFile(to, *content);
}

auto IsWithin(const std::filesystem::path& dir, const std::filesystem::path& p)
    -> bool {
  const std::filesystem::path relative =
      p.lexically_normal().lexically_relative(dir.lexically_normal());
  return !relative.empty() && *relative.begin() != "..";
}

}  // namespace lyra::driver
