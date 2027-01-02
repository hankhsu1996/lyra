#pragma once

#include <cstddef>
#include <deque>
#include <optional>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <variant>
#include <vector>

namespace slang::ast {
class HierarchicalReference;
class InstanceBodySymbol;
class InterfacePortSymbol;
class Scope;
class Symbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Where a hierarchical name lands first once it leaves the instance it is
// written in: the scope the upward search found it in (LRM 23.8), or the
// top-level instance a path from the top starts at (LRM 23.6). `scope` is an
// instance's body or a generate block, `instance` the body of the instance it
// stands in, and the name continues downward from there.
//
// Which scope that is depends on where the instance stands, so two instances
// of one definition may land differently; everything the name reaches after it
// is a declaration of whatever stands there. `carries` holds the scopes the
// classes the name passes through belong to (LRM 6.22) -- the class of each
// handle its path holds, and the class of each member it names -- since what
// the name spells below its landing is how the reader reaches them.
//
// `blocks_passed` holds, for each run of generate blocks the name passes below
// its landing, the last block of the run, in the order the name passes them.
// Which block a construct built is each object's construction and no part of
// the class of the scope holding it (LRM 27.4, 27.5), so the reader compiles
// against the class of each block it passes as well as the landing's, and two
// instances whose names land in scopes of one class compile differently where
// the blocks they pass below it differ. The last block of a run names those
// before it, which enclose it in one instance.
struct ClimbAnchor {
  const slang::ast::Scope* scope = nullptr;
  std::vector<const slang::ast::Scope*> blocks_passed;
  const slang::ast::InstanceBodySymbol* instance = nullptr;
  std::vector<const slang::ast::Scope*> carries;
};

// The scope a name written in `reader` lands in once it leaves `reader`, or
// nothing when it never does -- a name resolved inside the instance, or through
// one of its interface ports. The name is `found`, the declaration the search
// found, reached by `written`, the path the source wrote to it, which is empty
// for a name written plainly. A plain name lands where the search found it, in
// the scope enclosing the reader that declares it, as a module declared inside
// another reaches what that module declares (LRM 23.4, 24.3).
[[nodiscard]] auto LandingScope(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written,
    const slang::ast::InstanceBodySymbol& reader) -> const slang::ast::Scope*;

// Where a name written in `reader` lands once it leaves `reader`, with what the
// name passes below the scope it lands in; nothing when it never leaves.
[[nodiscard]] auto ClimbOutOf(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written,
    const slang::ast::InstanceBodySymbol& reader) -> std::optional<ClimbAnchor>;

// An interface port of an instance a path passes, which of the instances bound
// to it the path goes on from, by its position among them (LRM 25.3), and the
// body of that one.
struct PortPassed {
  const slang::ast::InterfacePortSymbol* port = nullptr;
  std::size_t position = 0;
  const slang::ast::Scope* onto = nullptr;
};

// A scope an instance a path passes is handed that the path goes on from, by
// its position among those handed to that instance.
struct HandedScopePassed {
  std::size_t position = 0;
  const slang::ast::Scope* onto = nullptr;
};

using ReachStep = std::variant<PortPassed, HandedScopePassed>;

// How a reader reaches a scope it writes no path to -- the scope a type it
// names belongs to (LRM 6.22), which may stand in another instance: from the
// reader itself through each of these in turn, each held by the instance the
// path has reached there, or from `scope`, where a name of the reader landed;
// and then down to the scope.
using ThroughMembers = std::vector<ReachStep>;
struct FromLanding {
  const slang::ast::Scope* scope = nullptr;
};
using ReachPath = std::variant<ThroughMembers, FromLanding>;

// For each scope a name of a reader carries, where the first of its names
// carrying it lands once it leaves the instance.
using CarriedLandings =
    std::unordered_map<const slang::ast::Scope*, const slang::ast::Scope*>;

// The carried landings of `landings`, given in the order the reader writes its
// names.
[[nodiscard]] auto CarriedLandingsOf(std::span<const ClimbAnchor> landings)
    -> CarriedLandings;

// How one reader, whose names carry the scopes of `carried`, reaches each scope
// it is asked for.
//
// Code names a type of another instance only through an interface port (LRM
// 6.18, 25.10), as a type it is handed (LRM 6.20.3), or as a declaration of the
// instance around its own definition (LRM 23.4), and what an instance reached
// so names, it names in the same ways. So every such type is of a scope some
// instance on the way is bound to or is handed, and the path ends there: the
// one through the fewest members, a port ahead of a handed scope, and each in
// the order the instance holds them. Two members leading to one instance name
// one type of it (LRM 6.22), and the elaborated type does not keep which the
// source wrote. A path goes on only from where a name could: the instance a
// handed structure came from may stand differently to the rest in instances
// sharing the reader's code, since no name leads through it.
//
// A scope nothing on the way holds is one the nearest scope around it that is
// held names below itself, as an interface names a type of an interface it
// builds, and is gone down to from there. Going down comes second because how
// the two stand to each other may differ between instances sharing the reader's
// code, where what each of them holds does not.
//
// What is left is a class only a name carries, reached from where the first
// name passing through it landed once it left the instance.
class ReaderPaths {
 public:
  ReaderPaths(
      const slang::ast::InstanceBodySymbol& reader, CarriedLandings carried);

  // The path to `target`, and nothing for a scope of the instance a virtual
  // interface type stands for, which is no object of the design (LRM 25.9).
  [[nodiscard]] auto To(const slang::ast::Scope& target)
      -> std::optional<ReachPath>;

 private:
  // Adds what the next scope to visit holds.
  void VisitNext();
  // Adds the scope `step` leads to from the instance whose body is `from`,
  // where no path leads there yet.
  void Reach(const slang::ast::InstanceBodySymbol& from, ReachStep step);

  const slang::ast::InstanceBodySymbol* reader_;
  CarriedLandings carried_;
  // Each scope reached so far and the first path there.
  std::unordered_map<const slang::ast::Scope*, ThroughMembers> paths_;
  // The scopes a path may go on from, in the order they were reached, and the
  // instances one already has. Two interfaces may each be bound to a port of
  // the other.
  std::deque<const slang::ast::Scope*> to_visit_;
  std::unordered_set<const slang::ast::InstanceBodySymbol*> visited_;
};

}  // namespace lyra::lowering::ast_to_hir
