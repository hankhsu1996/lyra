#include "lyra/lowering/ast_to_hir/bodies.hpp"

#include <format>
#include <memory>
#include <string>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/structural_identity.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::lowering::ast_to_hir {

auto Bodies::Intern(
    const hir::CompilationUnit& lowered,
    std::shared_ptr<const source::SpanTable> spans) -> InternedBody {
  if (lowered.name != unit_) {
    unit_ = lowered.name;
    by_name_.clear();
  }
  const stable_hash::Fingerprint identity = hir::IdentityOf(lowered);
  // What the code of any specialization read of the classes its arguments name
  // is no part of its name, since it states no argument, and may differ between
  // two of them, so its body is named by that too.
  const stable_hash::Fingerprint named =
      std::holds_alternative<hir::AnySpecialization>(lowered.code_of)
          ? identity
          : hir::NameOf(lowered);
  std::string name = std::format(
      "{}#{}", lowered.name, stable_hash::HexOf(named).substr(0, kNameDigits));
  if (const auto held = by_name_.find(name); held != by_name_.end()) {
    if (held->second.named != named) {
      throw InternalError(
          std::format(
              "Bodies: two lowerings of '{}' that state different code reached "
              "one name -- please report this as a bug",
              lowered.source_name));
    }
    if (held->second.identity != identity) {
      throw InternalError(
          std::format(
              "Bodies: two lowerings of '{}' state the same code and hold "
              "different HIR -- please report this as a bug",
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
    return InternedBody{
        .name = std::move(name),
        .compiles_its_body = false,
        .fingerprint = identity};
  }
  by_name_.emplace(
      name,
      Held{.named = named, .identity = identity, .spans = std::move(spans)});
  return InternedBody{
      .name = std::move(name),
      .compiles_its_body = true,
      .fingerprint = identity};
}

}  // namespace lyra::lowering::ast_to_hir
