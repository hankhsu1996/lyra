#pragma once

#include <cstddef>
#include <map>
#include <memory>
#include <string>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::lowering::ast_to_hir {

// What interning one lowering's HIR answered: the name of the body it is,
// whether this is the first lowering of its unit to come out as that body,
// which is the one that goes on to be compiled, and the fingerprint of the HIR
// that body is, the declarations of other units it read included.
struct InternedBody {
  std::string name;
  bool compiles_its_body = false;
  stable_hash::Fingerprint fingerprint;
};

// The bodies the lowerings of one unit have come out as, each held once under
// its name, which is its unit and the leading digits of the fingerprint of the
// code it states. Two lowerings stating the same code are one body, and what
// they read of other units is alike, since the code names what it reads; code
// that is any specialization's (LRM 8.25) names none of its arguments, so there
// what it read of them is part of the name. Each fingerprint is held beside the
// name, so a lowering that reaches a held name with either one different is
// reported rather than taken for the body held. Where the definition's own text
// lies is the same for every lowering stating the same code, since one text
// lowered alike was read from one place; text a bind directive wrote into an
// object (LRM 23.11) lies wherever that directive is, which the object is
// handed, so it parts no two bodies. The lowerings of one unit are interned one
// after another, so a lowering of another unit lets go of everything held, and
// what is held is one unit's at a time.
//
// The name joins the unit and the digits by a character no simple identifier
// holds (LRM 5.6), so that no design element's name reads as a body of
// another's.
class Bodies {
 public:
  // The body `lowered`, whose pieces of source lie where `spans` says, comes
  // out as: the one held under the name its code gives it, where there is one,
  // and otherwise a new one, under which it is then held.
  auto Intern(
      const hir::CompilationUnit& lowered,
      std::shared_ptr<const source::SpanTable> spans) -> InternedBody;

 private:
  // How many hex digits of the fingerprint of its code a body's name carries:
  // 64 bits, where two codes of one unit meeting by chance is not a case to
  // answer, and a name a reader can still take in.
  static constexpr std::size_t kNameDigits = 16;

  // The fingerprints of a body held, the one it is named by and that of its
  // HIR, and where the pieces of source it names lie.
  struct Held {
    stable_hash::Fingerprint named;
    stable_hash::Fingerprint identity;
    std::shared_ptr<const source::SpanTable> spans;
  };

  // The unit whose bodies are held.
  std::string unit_;
  std::map<std::string, Held> by_name_;
};

}  // namespace lyra::lowering::ast_to_hir
