#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/symbol_table.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::mir {
class CompilationUnit;
struct CallableCode;
struct ClosureDecl;
struct Block;
}  // namespace lyra::mir

namespace lyra::lowering::hir_to_mir {

// How a body uses a captured binding (its carrier/view, the snapshot-vs-alias
// axis of the captured field's type). A snapshot owns a copy taken at
// construction; an alias is a reference variable over a live cell; an owning
// carrier is a copy of a shared handle that keeps its referent alive (LRM 6.21
// activation).
enum class CaptureView : std::uint8_t {
  kSnapshot,
  kAlias,
  kOwning,
};

// Whether the captured field aliases the origin's live storage rather than
// holding a value of its own.
[[nodiscard]] constexpr auto CapturesByReference(CaptureView view) -> bool {
  switch (view) {
    case CaptureView::kAlias:
      return true;
    case CaptureView::kSnapshot:
    case CaptureView::kOwning:
      return false;
  }
  throw InternalError("hir_to_mir::CapturesByReference: unknown CaptureView");
}

// What a callable body reads directly: an activation local / parameter of this
// callable (a `LocalId` in its `locals` arena), or a captured field of the
// closure this body belongs to (a `FieldId` in the closure's `fields` arena). A
// reference is one or the other, never disguised. The field id is assigned when
// the capture is discovered and is stable: the invoke body reads by it and is
// never rewritten when the closure's physical field layout is canonicalized.
struct BodyBindingRef {
  std::variant<mir::LocalId, mir::FieldId> ref;
};

// The per-body capture policy: how this body views each origin it captures. The
// receiver, the declaring instance, the run-time class, the construction table
// and where the body was called are copied into the closure (snapshot), but a
// receiver that lives while referenced is reached through a share of it, which
// is owning, as a synthesized activation handle is; an origin in the
// construction-scope set -- a `fork` branch's own block-item declarations -- is
// snapshotted; any other enclosing origin aliases the live cell. A non-fork
// closure leaves the set empty, so every forwarded source binding aliases.
struct CapturePolicy {
  std::set<BindingOriginId> snapshot_set;

  [[nodiscard]] auto ViewFor(const BindingOriginId& origin) const
      -> CaptureView {
    const auto as_the_set_says = [&] {
      return snapshot_set.contains(origin) ? CaptureView::kSnapshot
                                           : CaptureView::kAlias;
    };
    return std::visit(
        Overloaded{
            [](const ReceiverOrigin&) { return CaptureView::kSnapshot; },
            [](const DeclaringInstanceOrigin&) {
              return CaptureView::kSnapshot;
            },
            [](const RunTimeClassOrigin&) { return CaptureView::kSnapshot; },
            [](const ConstructionTableOrigin&) {
              return CaptureView::kSnapshot;
            },
            [](const CallerLocationOrigin&) { return CaptureView::kSnapshot; },
            [](const ReceiverShareOrigin&) { return CaptureView::kOwning; },
            [](const SynthesizedOrigin&) { return CaptureView::kOwning; },
            [&](const ProceduralOrigin&) { return as_the_set_says(); },
            [&](const SubroutineStaticOrigin&) { return as_the_set_says(); },
            [&](const IteratorOrigin&) { return as_the_set_says(); },
            [&](const PatternOrigin&) { return as_the_set_says(); }},
        origin);
  }
};

// The binding-resolution context for one callable body. It owns no IR of its
// own; it writes bindings into the callable code being built and, for a
// closure, reads capture sources into the parent's construction-site block and
// captured fields into the closure declaration. A reference resolves within
// this one body (a `LocalRef` against `locals`, or a field access over the
// closure receiver); a binding declared in an enclosing body reaches this one
// only by capture, forwarded one boundary at a time along the lexical parent.
//
// This is not a block scope: a block governs declaration placement, visibility,
// and cleanup ordering, never reference resolution.
class CallableBindings {
 public:
  // A root body (a process / method / subroutine / constructor): it declares
  // every binding it names; it never forwards and captures nothing.
  CallableBindings(const mir::CompilationUnit& unit, mir::CallableCode& code)
      : unit_(&unit), code_(&code) {
  }

  // A closure body, `invoke`: bindings it does not declare are captured from
  // `parent`, their sources read into `capture_site` (a block of the parent)
  // and their fields added to the closure declaration `decl`, with the
  // snapshot-vs-alias view chosen by `policy`. The closure receiver -- the
  // closure as `kind` enters it, typed from `closure_id` -- is materialized
  // here as the body's `locals[0]`; a captured read is a field access over it.
  CallableBindings(
      const mir::CompilationUnit& unit, mir::ClosureDecl& decl,
      mir::CallableCode& invoke, mir::ClosureId closure_id,
      support::ClosureKind kind, CallableBindings& parent,
      mir::Builder capture_site, CapturePolicy policy);

  CallableBindings(const CallableBindings&) = delete;
  auto operator=(const CallableBindings&) -> CallableBindings& = delete;
  CallableBindings(CallableBindings&&) = delete;
  auto operator=(CallableBindings&&) -> CallableBindings& = delete;
  ~CallableBindings() = default;

  // Declare a binding with a cross-body identity in this callable's `locals`,
  // recording it as the origin's canonical carrier here. `DeclareNamed` is for
  // a local the source declared and carries the identifier it wrote;
  // `Declare` is for one the lowering seeds an origin with -- a receiver, or
  // the instance a body of a replicated class reaches without an object --
  // which the source never wrote and no identifier reaches.
  auto DeclareNamed(BindingOriginId origin, std::string name, mir::TypeId type)
      -> mir::LocalId;
  auto Declare(BindingOriginId origin, mir::TypeId type) -> mir::LocalId;

  // Declare a binding for one variable of a procedural body, under whatever the
  // front end recorded for it. That layer names a variable the source declared
  // and leaves one it introduced itself unnamed, so this is the single place
  // the two are told apart on the way down.
  auto DeclareProcedural(
      BindingOriginId origin, const std::optional<std::string>& name,
      mir::TypeId type) -> mir::LocalId;

  // The outermost block of the body these bindings belong to. What is built
  // there lasts for one whole run of the body -- a process's, a call's, a
  // branch's.
  [[nodiscard]] auto RootBlock() const -> mir::Block&;

  // Declare a local with no cross-body identity (a lowering temporary used only
  // within this body). It is allocated in `locals` but never captured, and it
  // answers to no identifier: a local the source declared is one some other
  // body may reach, which is what an origin is for.
  auto DeclareAnonymous(mir::TypeId type) -> mir::LocalId;

  // The unit this body is part of, which states every type and record its
  // nodes are of.
  [[nodiscard]] auto Unit() const -> const mir::CompilationUnit&;

  // A label no other statement of this body carries.
  [[nodiscard]] auto NextLabel() -> mir::LabelId {
    return mir::LabelId{label_count_++};
  }

  // Make `origin` available as a body binding here, forwarding it through the
  // lexical parent one boundary at a time and recording the canonical carrier.
  // A second call for the same origin returns the same binding.
  auto EnsureCarrier(BindingOriginId origin) -> BodyBindingRef;

  // The place of a binding owned by this body, typed from its arena: the local
  // itself, or for a captured field the field of the closure receiver, whose
  // operand is appended to `block` and which is appended to the same block.
  [[nodiscard]] auto MakeBindingPlace(
      BodyBindingRef ref, mir::Builder block) const -> mir::Expr;
  [[nodiscard]] auto TypeOf(BodyBindingRef ref) const -> mir::TypeId;

  // Whether `origin` has a carrier here or in a body enclosing this one.
  [[nodiscard]] auto Provides(BindingOriginId origin) const -> bool;

  // Freeze the capture set: compute the closure's canonical field order (by
  // binding origin), and return the closure's field initializers keyed by field
  // id. The invoke body is untouched -- it already reads each capture by its
  // stable field id. Closure bodies only.
  auto Finalize() -> std::vector<mir::FieldInit>;

 private:
  struct CaptureEntry {
    BindingOriginId origin;
    mir::ExprId source{};
  };

  // The object this closure's body runs on, where the closure holds a share of
  // it: the closure captures the share alone, and its body takes the object's
  // address from it once, where the body begins, so the one field that keeps
  // the object alive is also the one every member access goes through.
  auto ReceiverThroughShare() -> BodyBindingRef;

  const mir::CompilationUnit* unit_;
  mir::CallableCode* code_;
  mir::ClosureDecl* closure_decl_ = nullptr;
  mir::ClosureId closure_id_{};
  CallableBindings* parent_ = nullptr;
  std::optional<mir::Builder> capture_site_;
  CapturePolicy policy_;
  mir::LocalId self_local_{};
  mir::TypeId self_ptr_type_{};
  base::SymbolTable<mir::FieldId, CaptureEntry> captures_;
  std::map<BindingOriginId, BodyBindingRef> available_;
  std::uint32_t label_count_ = 0;
};

// A statement of one body that a break may leave. It is labeled only once a
// break asks for it, so a statement nothing leaves early carries no label.
class BreakTarget {
 public:
  explicit BreakTarget(CallableBindings& bindings) : bindings_(&bindings) {
  }

  // The label a break leaving this statement names.
  [[nodiscard]] auto Name() -> mir::LabelId {
    if (!label_.has_value()) {
      label_ = bindings_->NextLabel();
    }
    return *label_;
  }

  // The label this statement carries, read once everything inside it is
  // lowered.
  [[nodiscard]] auto Label() const -> std::optional<mir::LabelId> {
    return label_;
  }

 private:
  CallableBindings* bindings_;
  std::optional<mir::LabelId> label_;
};

}  // namespace lyra::lowering::hir_to_mir
