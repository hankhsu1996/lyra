#pragma once

#include <compare>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::hir {

// The storage a name a view defines designates. LRM 25.5.4 sends a modport
// expression to LRM 23.3.3 for what it may be, and a connection there is a
// continuous assignment whose sink is an lvalue -- so a name the view admits a
// write to always designates storage, and a name it offers only for reading
// does where its expression names some. The parts are that storage: one per
// declaration the expression joins, most significant first, as LRM 23.2.2.1
// orders the names a concatenation bundles. A name designating one declaration
// has one part, which is this shape with one entry rather than a case of its
// own.
struct ViewDefinedPlace {
  std::vector<MemberProjection> parts;

  // The type the name itself has, which is the expression's self-determined
  // one (LRM 25.5.4). It is not always the type of the storage underneath: a
  // concatenation is unsigned and as wide as its parts together (LRM 11.4.12),
  // so a view joining even one signed declaration gives the name a type its
  // part does not have, and a referrer that reached only the part would read a
  // different value.
  TypeId type;

  auto operator==(const ViewDefinedPlace&) const -> bool = default;
};

// The value of a name that designates no storage, which only a name offered for
// reading may be: a constant, an arithmetic over the interface's members, an
// element a variable picks. It crosses as the subroutine the interface carries
// the evaluation out in, since the expression names declarations that mean
// nothing where this signature is read.
//
// `reads` is each member the expression reads, in the order the subroutine
// takes them by read-only reference, so that a use of the name says as of when
// each is read: now, or as it was sampled (LRM 16.5.1). Any of them changing
// is also what changes the value, which a process waiting on the name waits
// for. LRM 25.5 confines those names to the interface's own declarations, so
// each is a member it published.
//
// `reads_triggered_state` says whether the expression asks an event for its
// triggered state, whose past value no member handed over holds: it is what the
// event answered as the earlier step ended (LRM 15.5.3, 16.5.1).
struct ViewComputedValue {
  PublishedCallableId evaluate;
  std::vector<PublishedMemberId> reads;
  bool reads_triggered_state = false;

  auto operator==(const ViewComputedValue&) const -> bool = default;
};

// What one port identifier of a modport means (LRM 25.5). Which of the two it
// is follows from the expression the view wrote. The direction the view
// declared is on no signature: a referrer never asks for it, it asks what the
// name is, and that is this.
using ViewDefinedName = std::variant<ViewDefinedPlace, ViewComputedValue>;

// What a change to a name a view defines is a change to, and so what a process
// waiting on the name waits on: a place is watched at the members it
// designates, and a computed value at every member its expression reads.
[[nodiscard]] inline auto WatchedMembers(const ViewDefinedName& meaning)
    -> std::vector<PublishedMemberId> {
  return std::visit(
      Overloaded{
          [](const ViewDefinedPlace& place) {
            std::vector<PublishedMemberId> members;
            members.reserve(place.parts.size());
            for (const MemberProjection& part : place.parts) {
              members.push_back(part.member);
            }
            return members;
          },
          [](const ViewComputedValue& computed) { return computed.reads; }},
      meaning);
}

// One port identifier a modport defined for itself (LRM 25.5.4). An identifier
// the view wrote no expression for is absent here: that one is the interface
// item serving twice, already on the member list, and a referrer reaches it
// there exactly as it reaches a name on an unrestricted port.
struct PublishedModportPort {
  std::string name;
  ViewDefinedName meaning;

  auto operator==(const PublishedModportPort&) const -> bool = default;
};

// Where a port identifier sits among those its modport defined for itself.
struct PublishedModportPortIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PublishedModportPortId = base::Id<PublishedModportPortIdTag>;

// A named view of what an interface publishes (LRM 25.5). It narrows which
// names a module written against it may use, and it names things of its own, so
// the view itself is part of the publication rather than something a referrer
// derives from the members. Each name it defines is found by its spelling.
struct PublishedModport {
  std::string name;
  base::IndexedArena<
      PublishedModportPort, PublishedModportPortId, base::ByName<std::string>>
      ports;

  auto operator==(const PublishedModport&) const -> bool = default;
};

// Where a modport sits among those its interface published.
struct PublishedModportIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PublishedModportId = base::Id<PublishedModportIdTag>;

// Where a name a view defines sits among what its scope published: the view,
// then the name within it. Two views may each define a name of the same
// spelling and mean different storage (LRM 25.5.4), so a reference names the
// position and not the spelling.
struct PublishedViewNameId {
  PublishedModportId modport;
  PublishedModportPortId port;

  auto operator<=>(const PublishedViewNameId&) const
      -> std::strong_ordering = default;
};

}  // namespace lyra::hir
