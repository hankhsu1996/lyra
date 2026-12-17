#pragma once

#include <cstdint>
#include <map>
#include <memory>
#include <string>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/source/span_table.hpp"

namespace lyra::lowering::ast_to_hir {

// What interning one lowering's HIR answered: the name of the body it is, and
// whether this is the first lowering of its unit to come out as that body,
// which is the one that goes on to be compiled.
struct InternedBody {
  std::string name;
  bool compiles_its_body = false;
};

// The bodies the lowerings of one unit have come out as, each held once under
// the digest of the stable form of its code, which is what tells one body from
// another; the form itself is held beside it, so two codes reaching one digest
// are reported rather than taken for one. Where the definition's own text lies
// is the same for every lowering stating the same code, since one text lowered
// alike was read from one place; text a bind directive wrote into an object
// (LRM 23.11) lies wherever that directive is, which the object is handed, so
// it parts no two bodies. The lowerings of one unit are interned one after
// another, so a lowering of another unit lets go of everything held, and what
// is held is one unit's at a time.
//
// A body is named by its unit and the digest of its code, joined by a
// character no simple identifier holds (LRM 5.6), so that no design element's
// name reads as a body of another's.
class Bodies {
 public:
  // The body `lowered`, whose pieces of source lie where `spans` says, comes
  // out as: the one held under the digest of its code, where there is one,
  // and otherwise a new one, under which it is then held.
  auto Intern(
      const hir::CompilationUnit& lowered,
      std::shared_ptr<const source::SpanTable> spans) -> InternedBody;

 private:
  // The stable form of a body held, where the pieces of source it names lie,
  // and its name.
  struct Held {
    std::string code;
    std::shared_ptr<const source::SpanTable> spans;
    std::string name;
  };

  // The unit whose bodies are held.
  std::string unit_;
  std::map<std::uint64_t, Held> by_code_;
};

}  // namespace lyra::lowering::ast_to_hir
