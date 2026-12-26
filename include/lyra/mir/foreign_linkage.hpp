#pragma once

#include <string>

namespace lyra::mir {

// The C linkage contract of a name that crosses the DPI-C boundary, in either
// direction: of an `import "DPI-C"`, whose definition the user's C provides
// (LRM 35.4), and of the symbol an `export "DPI-C"` is called by (LRM 35.7).
//
// A foreign name is program-global and lives in its own name space, distinct
// from any compilation-unit scope (LRM 35.4, 35.7), and all declarations
// sharing one name must agree on one prototype (LRM 35.5.4), which whatever
// holds this linkage states. The source language and calling convention are
// implicitly C, the only foreign linkage today; a second linkage adds them
// here.
struct ForeignLinkage {
  std::string foreign_name;

  auto operator==(const ForeignLinkage&) const -> bool = default;
};

}  // namespace lyra::mir
