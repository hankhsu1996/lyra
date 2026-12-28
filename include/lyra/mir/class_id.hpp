#pragma once

#include "lyra/base/id.hpp"

namespace lyra::mir {

// Identity of a class declaration within a compilation unit -- a module, a
// generate scope, or a SystemVerilog class. A reference to a class (a
// member's pointee, a constructed type, a receiver type) names this id, and the
// unit's class registry resolves it to the declaration. Unlike the scope-local
// arena ids (an expression, a statement, a member), this id is unit-wide: it
// resolves without holding the class's container, since a class can be named
// from a position that does not enclose it.
struct ClassIdTag {};
using ClassId = base::Id<ClassIdTag>;

}  // namespace lyra::mir
