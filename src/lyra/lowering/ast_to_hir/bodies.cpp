#include "lyra/lowering/ast_to_hir/bodies.hpp"

#include <cstddef>
#include <format>
#include <memory>
#include <string>
#include <utility>
#include <vector>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/dump.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::lowering::ast_to_hir {

auto Bodies::Intern(
    const hir::CompilationUnit& lowered,
    std::shared_ptr<const source::SpanTable> spans) -> InternedBody {
  if (lowered.name != unit_) {
    unit_ = lowered.name;
    held_.clear();
    by_text_.clear();
  }
  const stable_hash::Fingerprint text =
      stable_hash::FingerprintOfText(hir::DumpImplementation(lowered));
  std::vector<std::size_t>& alike = by_text_[text];
  for (const std::size_t held : alike) {
    if (held_[held].body == lowered && *held_[held].spans == *spans) {
      return InternedBody{.name = held_[held].name, .compiles_its_body = false};
    }
  }
  std::string name = held_.empty()
                         ? lowered.name
                         : std::format("{}#{}", lowered.name, held_.size());
  alike.push_back(held_.size());
  held_.push_back(
      Held{.body = lowered, .spans = std::move(spans), .name = name});
  return InternedBody{.name = std::move(name), .compiles_its_body = true};
}

}  // namespace lyra::lowering::ast_to_hir
