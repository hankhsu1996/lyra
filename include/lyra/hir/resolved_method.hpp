#pragma once

#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/hir/subroutine_prototype.hpp"

namespace lyra::hir {

struct ResolvedMethodIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ResolvedMethodId = base::Id<ResolvedMethodIdTag>;

// What a resolved method is entered with ahead of its formals: the object being
// built, as a constructor and what evaluates a default of one are; the run-time
// class it runs for, as a static method of a class that has one is (LRM 8.10,
// 8.25); or nothing, as a static method of any other class is.
enum class ResolvedMethodLead : std::uint8_t { kObject, kRunTimeClass, kNone };

// A static method (LRM 8.10) or a constructor (LRM 8.7) of a class of another
// unit that the code of a specialization calls, or a function evaluating a
// default of one (LRM 13.5.3), as far as that code relies on it. One code may
// serve several specializations of a class (LRM 8.25), each calling a method
// of a class of its own there, so the code states what a call passes and
// awaits, and which method it is stands with the specialization, at the same
// position.
struct ResolvedMethod {
  SubroutinePrototype prototype;
  // At the position of each formal that has a default, what evaluates it.
  std::vector<std::optional<ResolvedMethodId>> defaults;
  ResolvedMethodLead lead;

  auto operator==(const ResolvedMethod&) const -> bool = default;
};

}  // namespace lyra::hir
