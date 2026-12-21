#include "lyra/driver/notices.hpp"

#include <expected>
#include <filesystem>
#include <span>
#include <string>
#include <string_view>
#include <utility>

#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/observed/inputs.hpp"

namespace lyra::driver {

namespace {

// `notice` onto the end of `out`, after a blank line where `out` already holds
// one, ending with a newline whether or not its file does.
void AppendNotice(std::string& out, std::string_view notice) {
  if (!out.empty()) {
    out += '\n';
  }
  out += notice;
  if (!out.empty() && out.back() != '\n') {
    out += '\n';
  }
}

}  // namespace

auto ProgramNotices(
    const std::filesystem::path& runtime_notices,
    std::span<const LibraryNotices> libraries) -> diag::Result<std::string> {
  auto runtime_text = observed::ReadFile(runtime_notices);
  if (!runtime_text) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, std::move(runtime_text.error()));
  }
  std::string notices;
  AppendNotice(notices, *runtime_text);
  for (const LibraryNotices& library : libraries) {
    // A library's name opens its notices, as a component's heading opens each
    // of the runtime's.
    std::string block = library.name + "\n";
    for (const std::filesystem::path& file : library.files) {
      auto text = observed::ReadFile(file);
      if (!text) {
        return diag::Fail(
            diag::DiagCode::kHostIoError,
            "cannot read '{}', which library '{}' names among the files its "
            "notices are in",
            file.string(), library.name);
      }
      AppendNotice(block, *text);
    }
    AppendNotice(notices, block);
  }
  return notices;
}

}  // namespace lyra::driver
