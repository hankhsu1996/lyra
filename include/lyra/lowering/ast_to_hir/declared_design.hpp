#pragma once

#include <cstddef>
#include <memory>
#include <optional>
#include <span>
#include <string>

#include <slang/ast/Compilation.h>

#include "lyra/diag/sink.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/unit_signatures.hpp"
#include "lyra/source/span.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/lowering_policy.hpp"

namespace lyra::lowering::ast_to_hir {

// Driver-supplied facts threaded into AST-to-HIR lowering. `Compilation&` is
// the slang elaboration root. The assertion policy is what decides whether an
// assertion construct is elided rather than refused.
class LowerCompilationFacts {
 public:
  LowerCompilationFacts(
      slang::ast::Compilation& compilation,
      support::AssertionPolicy assertion_policy)
      : compilation_(&compilation), assertion_policy_(assertion_policy) {
  }

  [[nodiscard]] auto Compilation() const -> slang::ast::Compilation& {
    return *compilation_;
  }
  [[nodiscard]] auto AssertionPolicy() const -> support::AssertionPolicy {
    return assertion_policy_;
  }

 private:
  slang::ast::Compilation* compilation_;
  support::AssertionPolicy assertion_policy_;
};

// A top-level block is an auto-promoted, uninstantiated module, named four
// times because the names answer different questions: the first two coincide
// only when the identifier needs no escaping, the first and the unit only when
// the definition has one unit in the design, and the second and the lowering
// unless the front end left the top pointing at an earlier instance's body.
// The design root builds a top as a parent leaving every parameter to its
// default would, so an instance so left that the front end found alike the top
// is served by one lowering with it, and one given a value elsewhere is an
// elaborated body of its own.
struct TopLevelUnit {
  // What the design's hierarchy shows for this top. Nothing instantiates a
  // top, so it stands under its own module identifier (LRM 23.3), and that is
  // the identifier an upward hierarchical name matches.
  std::string instance_name;
  // That identifier as a hierarchical name writes it (LRM 23.6), which is what
  // the top reports as its own name.
  std::string name_in_a_path;
  // The kind of design element it is an instance of.
  hir::DesignElementKind instantiated = hir::DesignElementKind::kModule;
  // The unit it is an instance of, which names its published class.
  std::string unit_name;
  // The lowering it is built from, by that lowering's name.
  std::string lowering;
  // Where its design element is declared. Nothing instantiates a top, so no
  // text writes the connections of its ports, and what is reported of one is
  // reported here.
  source::Span span;
};

// The design once every unit has declared itself and before any unit's bodies
// are lowered: where the design begins, every namespace the design declares,
// then every lowering of a design element reachable from the tops, each tagged
// with whether its instances exist as objects, together with what each
// published. A unit reads only its own scope, the frontend, and what the other
// units published -- never their bodies -- so its bodies lower into a
// self-contained unit with no cross-unit HIR references.
//
// What is held between the two steps is what each unit published and, for each
// lowering, what it is made from -- a namespace, or the instance a body is
// lowered for -- so what the design holds follows its units and its instances,
// never every lowering's declarations at once. A lowering declares again in
// its turn, as rustc builds an instance's body only when its code is generated,
// and its declarations, bodies and what is found of the text it reads exist
// only while it is being lowered and handed on, what a scope of it declares
// only while that scope is. The elaborated AST they are lowered from is held
// here as well, since the units are its only readers, and is released with
// everything else read of it once the last lowering's turn is over, as rustc
// drops what AST lowering reads of its resolver once every owner is lowered.
// What composes the design from its units reads only what they published.
//
// The frontend is read by one unit at a time. It elaborates what a reader
// first touches, without synchronizing that, and a unit's lowering reaches
// past its own body -- a name walks the elaborated hierarchy to whatever
// instance it lands on -- so what the units read cannot be elaborated in
// advance short of elaborating every instance, which costs a design with
// repeated instances several times the frontend's memory. A frontend that
// synchronized its own first-read computation could be read by every unit at
// once. What follows a unit's HIR reads no frontend, so it runs as wide as its
// caller allows.
class DeclaredDesign {
 public:
  // Declares every unit of `front_end`. A unit whose declarations fail is
  // reported and the rest declare anyway, so one run accounts for every unit;
  // nothing comes back after any such failure, because a body resolves names
  // against what the units published and would fail for want of a publication
  // nobody made, burying the account this step exists to give.
  //
  // A top is where the design begins, so nothing instantiates it and its ports
  // are connected to nothing. Two kinds of port may not be left unconnected --
  // an interface port (LRM 23.3.3.4) and a `ref` port (LRM 23.3.3.2) -- so a
  // module declaring either is a design element and not a design, and is
  // reported. So is one whose definition pulls its unconnected inputs (LRM
  // 22.9) where an input has a position that is no bit, which the pull gives
  // no value.
  //
  // Each elaborated body the front end did not share is lowered once, for the
  // instance it was elaborated for; an instance the front end left pointing at
  // an earlier instance's body is served by that one's lowering. Lowerings
  // whose HIR comes out equal are one body.
  static auto Declare(
      std::unique_ptr<slang::ast::Compilation> front_end,
      support::LoweringPolicy policy, diag::DiagnosticSink& sink)
      -> std::optional<DeclaredDesign>;

  DeclaredDesign(DeclaredDesign&&) noexcept;
  auto operator=(DeclaredDesign&&) noexcept -> DeclaredDesign&;
  DeclaredDesign(const DeclaredDesign&) = delete;
  auto operator=(const DeclaredDesign&) -> DeclaredDesign& = delete;
  ~DeclaredDesign();

  // Where the design begins, a subset of the compiled units: a unit reached
  // only through instantiation is compiled but is not a top.
  [[nodiscard]] auto Tops() const -> std::span<const TopLevelUnit>;

  [[nodiscard]] auto LoweringCount() const -> std::size_t;

  // Lowers the lowering at `index`, once, and releases everything it held for
  // it. Calls for different indices may come from several threads; they read
  // the frontend one at a time and in index order. What it comes out as is one
  // body of its unit, shared with every earlier lowering of the unit, in that
  // order, that came out as it; the lowerings of one unit stand at
  // consecutive indices, so what is held to compare against is one unit's.
  // Nothing comes back where the lowering holds what is not yet supported, or
  // where the compiler fails while lowering it; each such place, and the
  // failure, is reported into `sink`, with what it finds to warn of.
  auto LowerAt(std::size_t index, diag::DiagnosticSink& sink)
      -> std::optional<hir::Lowering>;

  // Releases the lowering at `index` without lowering it, in its turn, so the
  // ones after it still read the front end in index order.
  void PassOver(std::size_t index);

  // How many lowerings no turn has taken yet, each holding the front end, so
  // none is left once every lowering has had its turn.
  [[nodiscard]] auto PendingLoweringCount() const -> std::size_t;

  // What the design's units published, which is read by every unit's bodies
  // and by whatever composes the design from its units. Held past the last
  // lowering, which the front end is not.
  [[nodiscard]] auto Signatures() const -> const hir::UnitSignatures&;

 private:
  struct Units;
  explicit DeclaredDesign(std::unique_ptr<Units> units);

  std::unique_ptr<Units> units_;
};

}  // namespace lyra::lowering::ast_to_hir
