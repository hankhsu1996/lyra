#pragma once

#include <functional>
#include <map>
#include <string>
#include <utility>
#include <vector>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/construction_table.hpp"
#include "lyra/hir/scope_construction.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::lowering::hir_to_mir {

// One lowering of the design: the body its code is, what each scope of its
// objects makes at each of its instantiations and each place of each of its
// generates, and where each piece of the text supplied to its definition from
// outside it lies (LRM 23.11), in the order the body reads them, which is
// what lowerings sharing one body differ in that the body cannot state.
struct LoweringMade {
  std::string body;
  hir::ConstructionTable made;
  std::vector<source::Span> supplied_text;

  // What a lowering of `body` built as `construction` says builds, read off it
  // while its body is still held, since only the first lowering of a body
  // keeps it past HIR; `spans` says where the lowering's pieces lie.
  [[nodiscard]] static auto Of(
      const hir::CompilationUnit& body,
      const hir::ScopeConstruction& construction,
      const source::SpanTable& spans) -> LoweringMade {
    std::vector<source::Span> supplied;
    supplied.reserve(body.supplied_pieces.size());
    for (const source::SpanId piece : body.supplied_pieces) {
      supplied.push_back(spans.SpanOf(piece));
    }
    return LoweringMade{
        .body = body.body_name,
        .made = hir::ConstructionTable(body, body.root_scope, construction),
        .supplied_text = std::move(supplied)};
  }
};

// What each lowering of the design builds (LRM 23.3.2, 27), by its name.
// The design's own link-level unit states every lowering's tables from
// this, because which body is made at an instantiation depends on the instance
// being built and never on the code a referrer compiled.
struct DesignInstantiations {
  std::map<std::string, LoweringMade, std::less<>> by_lowering;
};

// Each piece of the text supplied to each lowering's definition from outside
// it, by the lowering's name and in the order its body reads them, as the
// design root numbers it. The root states where each lies as its own static
// data, which its code only names, so moving the text rewrites that data and
// leaves the root's code alone.
using SuppliedPieces =
    std::map<std::string, std::vector<source::SpanId>, std::less<>>;

}  // namespace lyra::lowering::hir_to_mir
