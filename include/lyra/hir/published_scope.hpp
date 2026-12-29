#pragma once

#include <cstdint>
#include <functional>
#include <optional>
#include <string>
#include <string_view>
#include <variant>

#include "lyra/base/id.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/hir/by_declaration.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_clocking.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// A loop generate a scope publishes, which a name steps through into one of
// its blocks (LRM 23.6, 27.4). How many blocks there are, which indices they
// stand at and which class each is, is what each construction of the holding
// scope counts out, so the class says none of it, and two objects of it may
// hold different numbers of them. Its member holds the blocks the object's
// own construction built, each under the value its index stood at, so a name
// asks for a block by that value; the front end resolved the name to a block
// built where it is read, and that block says what it was published as.
struct PublishedLoop {
  std::string name;

  auto operator==(const PublishedLoop&) const -> bool = default;
};

// A construct that builds at most one block: a block standing on its own, or a
// conditional (LRM 27.5). Which alternative stands, and so which class the
// block is, is chosen where the scope is built, so the class says nothing of
// it and objects of one class may have chosen differently. Its member holds
// the one object its scope built, as the base every block extends; a name
// reaching the block knows which block it reached, and so its class.
//
// `construct` is where the source wrote the construct among the generate
// constructs of its scope. A name finds the construct by that and not by a
// label: the alternatives of one conditional may share a label, and so may two
// conditionals of which a scope only ever builds one.
struct PublishedChoice {
  std::uint32_t construct = 0;

  auto operator==(const PublishedChoice&) const -> bool = default;
};

// Finds a published choice by where the source wrote its construct.
struct ByConstruct {
  using Key = std::uint32_t;
  using Hash = std::hash<std::uint32_t>;

  auto operator()(const PublishedChoice& choice) const -> std::uint32_t {
    return choice.construct;
  }
};

// Which of the loops a scope published, by its position among them.
struct PublishedLoopIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PublishedLoopId = base::Id<PublishedLoopIdTag>;

// Which of the constructs building at most one block a scope published, by its
// position among them.
struct PublishedChoiceIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PublishedChoiceId = base::Id<PublishedChoiceIdTag>;

// What a `disable` of a named block or task terminates (LRM 9.6.2): which
// block or task of the unit it is.
struct PublishedDisableTarget {
  support::DefPath path;

  auto operator==(const PublishedDisableTarget&) const -> bool = default;
};

// Finds a declaration by its `path` within the unit: a disable target by which
// block or task it is, a covergroup by where it is declared.
struct ByPath {
  using Key = support::DefPath;
  using Hash = std::hash<support::DefPath>;

  template <typename T>
  auto operator()(const T& declared) const -> const support::DefPath& {
    return declared.path;
  }
};

// Finds a class -- of the source language, or of a scope -- by the path it is
// published under.
struct ByClassPath {
  using Key = support::DefPath;
  using Hash = std::hash<support::DefPath>;

  template <typename T>
  auto operator()(const T& declared) const -> const support::DefPath& {
    return declared.class_path;
  }
};

// Which of the disable targets a scope published, by its position among them.
struct PublishedDisableTargetIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PublishedDisableTargetId = base::Id<PublishedDisableTargetIdTag>;

// How many modules connected to an interface instance define a subroutine the
// interface leaves to them (LRM 25.7): exactly one for an `extern` one, and
// any number, a call running every one, for an `extern forkjoin` task (LRM
// 25.7.4).
enum class ExternForm : std::uint8_t {
  kExtern,
  kExternForkJoin,
};

// A subroutine the scope declares and leaves to a module connected to it to
// define (LRM 25.7): which of the scope's published subroutines it is, and how
// many definitions it takes. A caller calls it like any other subroutine of the
// scope; what a definer needs beyond that is this, to hand its definition to
// the object it is connected to.
struct PublishedExtern {
  PublishedCallableId callable;
  ExternForm form = ExternForm::kExtern;

  auto operator==(const PublishedExtern&) const -> bool = default;
};

// Finds a subroutine the scope leaves to a connected module by which of the
// scope's published subroutines it is.
struct ByDefinedCallable {
  using Key = PublishedCallableId;
  using Hash = std::hash<PublishedCallableId>;

  auto operator()(const PublishedExtern& published) const
      -> const PublishedCallableId& {
    return published.callable;
  }
};

// Which of the subroutines a scope leaves to a connected module, by its
// position among them.
struct PublishedExternIdTag {
  static constexpr bool kStableWithinBody = true;
};
using PublishedExternId = base::Id<PublishedExternIdTag>;

// A subroutine a scope published, with which of the scope's published
// subroutines evaluates each formal's default.
using ScopeCallable = DeclaredSubroutine<PublishedCallableId>;

// The class of a scope of a unit -- an instance of the unit, or one of the
// generate blocks inside it (LRM 23.6 reaches a declaration of either by name):
// which class of the unit it is, the members another unit may name on it, the
// subroutines another unit may call on it, the generate constructs a name steps
// through into their blocks -- its loops, and the constructs that build at most
// one block -- what a `disable` of one of its named blocks or tasks ends, which
// of its subroutines a connected module defines, the clocking blocks it
// declares, and, for an instance, the views it offers over those members. A
// unit's name and the name of the class it builds are two facts, so a referrer
// reads the class it reaches here rather than deriving it from the unit it
// reached through. Every type here is one of the pool of whoever holds the
// record: the unit's signature, the unit's own scope, or a referrer's record of
// it.
//
// The class places the members first, then one member per loop, holding its
// blocks by the value each one's index stood at, then one per construct
// building at most one block, holding the block it built, then one per disable
// target, each list in the order it is given here: the order is as much a part
// of what is published as the names are, because a field's position is what
// fixes where its storage sits, and the declaring unit and every referrer lay
// the class out from these lists alone.
//
// `class_path` is where the class is declared: a generate block is a
// declaration nested in the scope holding it (LRM 27.3), so its class is one
// block step further in than that scope's, and the class of the unit's instance
// is the path of no steps.
struct ScopeClassSignature {
  support::DefPath class_path;
  base::IndexedArena<PublishedMember, PublishedMemberId, ByDeclaration> members;
  base::IndexedArena<ScopeCallable, PublishedCallableId, ByPrototypeName>
      callables;
  base::IndexedArena<PublishedLoop, PublishedLoopId, base::ByName<std::string>>
      loops;
  base::IndexedArena<PublishedChoice, PublishedChoiceId, ByConstruct> choices;
  base::IndexedArena<PublishedDisableTarget, PublishedDisableTargetId, ByPath>
      disable_targets;
  base::IndexedArena<PublishedExtern, PublishedExternId, ByDefinedCallable>
      externs;
  base::IndexedArena<
      PublishedModport, PublishedModportId, base::ByName<std::string>>
      modports;
  base::IndexedArena<
      PublishedClockingBlock, PublishedClockingBlockId,
      base::ByName<std::string>>
      clocking_blocks;

  // The member the scope published for the declaration `name` of the scope
  // `holder` of the unit, or nothing when it published none.
  [[nodiscard]] auto FindMember(
      std::string_view name, const support::DefPath& holder) const
      -> std::optional<PublishedMemberId> {
    return members.IdOf(
        support::QualifiedName{.within = holder, .name = std::string{name}});
  }

  // Where the view `modport` published the name `name`, or nothing when it
  // defined no such name -- which includes every name it offers under the
  // interface's own spelling, since those are reached as members.
  [[nodiscard]] auto FindViewName(
      std::string_view modport, std::string_view name) const
      -> std::optional<PublishedViewNameId> {
    const std::optional<PublishedModportId> view =
        modports.IdOf(std::string{modport});
    if (!view.has_value()) return std::nullopt;
    const std::optional<PublishedModportPortId> port =
        modports.Get(*view).ports.IdOf(std::string{name});
    if (!port.has_value()) return std::nullopt;
    return PublishedViewNameId{.modport = *view, .port = *port};
  }

  [[nodiscard]] auto ViewName(PublishedViewNameId id) const
      -> const ViewDefinedName& {
    return modports.Get(id.modport).ports.Get(id.port).meaning;
  }

  // The storage the name `id` stands for. Only a use of such a name is stated
  // by the name, a use of a computed one being a call.
  [[nodiscard]] auto ViewPlace(PublishedViewNameId id) const
      -> const ViewDefinedPlace& {
    const auto* place = std::get_if<ViewDefinedPlace>(&ViewName(id));
    if (place == nullptr) {
      throw InternalError(
          "ScopeClassSignature::ViewPlace: a name a view computes was read as "
          "storage -- please report this as a bug");
    }
    return *place;
  }

  // What evaluates the name `id`, which a call that is the name's value names.
  [[nodiscard]] auto ViewComputed(PublishedViewNameId id) const
      -> const ViewComputedValue& {
    const auto* computed = std::get_if<ViewComputedValue>(&ViewName(id));
    if (computed == nullptr) {
      throw InternalError(
          "ScopeClassSignature::ViewComputed: a name a view gives storage was "
          "called for its value -- please report this as a bug");
    }
    return *computed;
  }

  // Whether `place` is one place rather than a join. Joining is what gives a
  // name a type its parts do not have, so a single part already carrying the
  // name's type is the name, and one that does not was joined by the view.
  [[nodiscard]] auto IsOnePlace(const ViewDefinedPlace& place) const -> bool {
    if (place.parts.size() != 1) return false;
    const MemberProjection& part = place.parts.front();
    return part.TypeWithin(members.Get(part.member).type) == place.type;
  }

  auto operator==(const ScopeClassSignature&) const -> bool = default;
};

}  // namespace lyra::hir
