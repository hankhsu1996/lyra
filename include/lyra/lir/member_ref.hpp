#pragma once

#include "lyra/base/id.hpp"
#include "lyra/lir/type_id.hpp"

namespace lyra::lir {

// Where one declaration put one of its own members: the member's stable
// position in that declaration's own member list, carried over from the MIR
// field it lowers from. It is meaningless alone -- slot 0 of one declaration is
// unrelated to slot 0 of another -- which is why every use of one names the
// declaration beside it. Never a physical index or byte offset.
using MemberSlot = base::Id<struct MemberSlotTag>;

// Which member an access names: the declaration that declares it, and the slot
// that declaration gave it. Both halves are needed because a class extending
// another carries its base's members as well as its own and may declare one of
// the same name, so a slot alone does not say which storage is meant -- and
// which of the two an access means is fixed where the access is written, never
// by the object it runs on (LRM 8.14).
struct StatedMemberRef {
  TypeId declared_by;
  MemberSlot slot;

  auto operator==(const StatedMemberRef&) const -> bool = default;
};

}  // namespace lyra::lir
