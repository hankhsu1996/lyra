#include "lyra/lowering/ast_to_hir/bodies.hpp"

#include <cstdint>
#include <format>
#include <memory>
#include <string>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/dump.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::lowering::ast_to_hir {

auto Bodies::Intern(
    const hir::CompilationUnit& lowered,
    std::shared_ptr<const source::SpanTable> spans) -> InternedBody {
  if (lowered.name != unit_) {
    unit_ = lowered.name;
    by_code_.clear();
  }
  std::string code = hir::DumpImplementation(lowered);
  const std::uint64_t digest = NameDigest(code);
  if (const auto held = by_code_.find(digest); held != by_code_.end()) {
    if (held->second.code != code) {
      throw InternalError(
          std::format(
              "Bodies: two lowerings of '{}' that state different code reached "
              "one digest -- please report this as a bug",
              lowered.source_name));
    }
    if (*held->second.spans != *spans) {
      throw InternalError(
          std::format(
              "Bodies: two lowerings of '{}' state the same code from text of "
              "the definition lying in different places -- please report this "
              "as a bug",
              lowered.source_name));
    }
    return InternedBody{.name = held->second.name, .compiles_its_body = false};
  }
  std::string name = std::format("{}#{:016x}", lowered.name, digest);
  by_code_.emplace(
      digest,
      Held{.code = std::move(code), .spans = std::move(spans), .name = name});
  return InternedBody{.name = std::move(name), .compiles_its_body = true};
}

}  // namespace lyra::lowering::ast_to_hir
