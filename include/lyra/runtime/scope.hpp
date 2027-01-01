#pragma once

#include <cstdint>
#include <functional>
#include <memory>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/hierarchy_segment.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

// A node in the one canonical object tree. Every constructed
// SystemVerilog scope -- a module instance, a generate block, the
// implicit `$root` -- is a Scope.
//
// It is a value of a class like any other, which is where what it is of comes
// from; what this kind adds is its place in the tree (parent plus
// HierarchySegment, its child scopes) and the phases the runtime drives it
// through. The members its class declares are the class's own, placed after
// this part by whatever laid the class out. The runtime walks this same tree;
// there is no parallel topology. Every dynamic scheduler concern -- queues,
// the processes it keeps, deferred-effect attribution, ambient identity --
// lives on the Runtime, so beyond being a value of its class a scope
// contributes structural identity and nothing else.
class Scope : public GcObject {
 public:
  using ChildVisitor = std::function<void(Scope&)>;

  // Built when the object is created, in the run under way, before any
  // constructor of its class runs; the constructor then gives it its place
  // with `SetPlace`.
  Scope();
  ~Scope();
  Scope(const Scope&) = delete;
  auto operator=(const Scope&) -> Scope& = delete;
  Scope(Scope&&) = delete;
  auto operator=(Scope&&) -> Scope& = delete;

  // Where this scope stands: its parent and its segment. Its constructor gives
  // it before running anything of the scope's own, so nothing of it runs
  // placeless. The parent given here is the one the scope is attached under.
  void SetPlace(Scope* parent, HierarchySegment segment);

  // The scope this one is attached under, or null for the implicit `$root`.
  [[nodiscard]] auto Parent() const -> const Scope* {
    return parent_;
  }
  [[nodiscard]] auto Parent() -> Scope* {
    return parent_;
  }

  // The scope's structural identity at this level: the declaration of its
  // parent's class it fills, plus per-dimension indices (empty for a scalar,
  // `{i}` for a generate-for iteration, `{i, j}` for a multi-dim instance
  // array). Fixed at construction and never observed before then.
  [[nodiscard]] auto Segment() const -> const HierarchySegment&;

  // The LRM 27.6 display form of `Segment()` -- `loop[0]`, `m`, `gblk`.
  [[nodiscard]] auto DisplaySegment() const -> std::string;

  // Joins each ancestor's display segment with `.`, ordered from the outermost
  // inward (LRM 23.6), kept as a string or written into `out`. The walk stops
  // at the implicit `$root` so multi-top output reads `Top.mid.x` rather than
  // `$root.Top.mid.x`. Walked on demand rather than kept: a scope's place is
  // fixed once its constructor gives it.
  [[nodiscard]] auto HierarchicalPath() const -> lyra::value::String;
  void PrintHierarchicalPath(base::OutputStream& out) const;

  // The hierarchical name of what `below` names inside this scope: this
  // scope's own, then `below` joined by `.`, where it names anything (LRM
  // 21.2.1.5; `%m` resolves to this string).
  [[nodiscard]] auto HierarchicalPathOf(const lyra::value::String& below) const
      -> lyra::value::String;

  // What this scope's class states of its instances: what they state of
  // themselves, and what an instance does in each phase.
  [[nodiscard]] auto Info() const -> const abi::ScopeInfo& {
    return *RequireScopeClass(definition)->scope;
  }

  // Takes `child` into the tree, owned by the parent its constructor placed it
  // under, among the children the elaboration phases, a dump and a traversal
  // descend; returns it as a borrowed handle. Called once the child is built,
  // so a thrown constructor leaves nothing half-attached.
  static auto Attach(OwnedObject<Scope> child) -> Scope*;

  // Where a hierarchical name leaving this instance starts: of the scopes above
  // this one whose class is `cls` or extends it, the one past the first
  // `passed`, or past the topmost of them a top-level instance of it (LRM 23.6,
  // 23.8). The front end resolved the name to a declaration of that class, so
  // one stands there in every instance that resolution covered.
  [[nodiscard]] auto EnclosingScope(
      const abi::ObjectDefinition* cls, std::int64_t passed) -> Scope*;

  // This scope, once the interface port at `port` among the members its class
  // published is connected (LRM 25.3), which the scope around it does.
  [[nodiscard]] auto WithPortBound(std::int64_t port) -> Scope*;

  // Runs the body connecting the ports of the instances this scope holds,
  // where its class has one. The body connects the ones it is told to connect
  // now, so it is run as often as one of them is asked for.
  void ConnectChildPorts();

  // This instance's own source of seeds for the static processes and static
  // initializers declared within it (LRM 18.14.1). Meaningful on a module,
  // interface, or program instance; a caller names that instance rather than
  // asking a scope inside one to find it. Every instance's starts from the seed
  // of the run, which is what keeps one instance's draws out of another's.
  [[nodiscard]] auto InitializationSeeds() -> InitializationRng&;

  // The definition the scope comes from, the scopes it declares (LRM 37.10,
  // 37.12), and the data objects it declares (LRM 21.7.1.2).
  [[nodiscard]] auto Declarations() const -> const abi::ScopeDeclarations& {
    return Info().scope_declarations;
  }
  [[nodiscard]] auto Definition() const -> const abi::DefinitionRecord& {
    return *Declarations().definition;
  }

  // The scope's time precision as a power of ten (LRM Table 20-2): its
  // definition's own, the one it inherits, or the default where the source
  // states none (LRM 3.14.2.3).
  [[nodiscard]] auto TimePrecisionPower() const -> std::int8_t {
    return Definition().time_precision_power;
  }

  // The scope's time unit as a power of ten (LRM Table 20-2), as its
  // precision is.
  [[nodiscard]] auto TimeUnitPower() const -> std::int8_t {
    return Definition().time_unit_power;
  }

  // Per-scope lifecycle entries. Each runs what this scope's class does in one
  // elaboration phase, and does no tree recursion of its own -- the Runtime
  // drives the top-down walk.
  // The boundary between phases is a design-wide barrier maintained by the
  // Runtime: no scope's initialize observes any resolve mid-flight, and no
  // activate runs before every scope has initialized.
  //
  // `Resolve` executes every cross-instance route the scope
  // owns, binding each borrowed-pointer slot to the target's final
  // endpoint (an observable cell for a variable / net reference, an
  // alias for a `ref` port), and attaches cross-instance drivers. The
  // frontend has already proved every route has a determinate target,
  // so resolve is total: an unfilled route or type mismatch is a
  // compiler-invariant violation and surfaces here, not deferred to a
  // hot-path read.
  //
  // `Initialize` runs variable initializers; every reference across the
  // design is bound before it starts, so an initializer observes only
  // connected and bound values.
  //
  // `CreateProcesses` creates this scope's processes.
  void Resolve();
  void Initialize();
  void CreateProcesses();

  void ForEachChild(const ChildVisitor& fn);

  // The child `identifier` names at `indices`, one per dimension of what
  // declares it and none for a scope that is no element of an array (LRM 23.6);
  // null where this scope built none there. Asked once the design is built, the
  // first question of a scope making the table every one after it looks in, so
  // finding a child costs its name whatever stands beside it, and a scope never
  // asked keeps none.
  [[nodiscard]] auto ChildNamed(
      std::string_view identifier, std::span<const std::int64_t> indices)
      -> Scope*;

 private:
  class ChildrenByName;

  // The body the scope's class gives one phase, entered on this scope.
  void Enter(abi::ScopePhase abi::ScopeInfo::* phase);

  Scope* parent_ = nullptr;
  HierarchySegment segment_;
  // Physical containment: every runtime child scope this object owns
  // appears here once, in attach order.
  std::vector<OwnedObject<Scope>> attached_children_;
  // The same children by the names they are reached by, none until one is asked
  // for by name.
  std::unique_ptr<const ChildrenByName> children_by_name_;
  // LRM 18.14.1 puts one on each module, interface, and program instance. A
  // generate scope is none of those and nothing draws from the one it carries.
  InitializationRng initialization_seeds_;
};

}  // namespace lyra::runtime
