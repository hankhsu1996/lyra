#pragma once

#include <format>
#include <functional>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/symbol_table.hpp"
#include "lyra/base/time.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/passing.hpp"
#include "lyra/lowering/hir_to_mir/process_code.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"

namespace lyra::lowering::hir_to_mir {

struct AutomaticVarBinding {
  // The slot's declared MIR type. A `ref` / `const ref` formal's slot is the
  // library's reference, so a use of it reaches the place that reference
  // stands for rather than reading the slot as a value. The binding's
  // cross-body identity is its HIR procedural-var id, materialized through the
  // callable's binding context, not stored here.
  mir::TypeId type;
};

// LRM 6.21: an automatic variable -- a local, a formal, a function's result --
// a detached fork branch borrows and can outlive is promoted into a cell of its
// own, held by a shared pointer. Its reads and writes reach the cell through
// the pointer; a branch captures the pointer by value to keep the cell alive
// across the declaring frame's return.
struct PromotedVarBinding {
  BindingOriginId handle_origin;
  // The cell the handle holds, the observable cell every variable a body
  // declares is.
  mir::TypeId cell_type;
};

// The place a lifetime-extended automatic is: its cell, reached through the
// handle the body holds.
[[nodiscard]] auto PromotedVarPlace(
    const mir::TypePool& types, const WalkFrame& frame,
    const PromotedVarBinding& binding) -> mir::Expr;

// Where one HIR procedural var of this body keeps its storage: an in-frame
// local for an automatic, or a cell behind a shared pointer for a
// lifetime-extended automatic (LRM 6.21). Every var the body reaches has
// exactly one of these, so a reader visits the answer rather than probing one
// registry and falling back to another.
using ProceduralVarBinding =
    std::variant<AutomaticVarBinding, PromotedVarBinding>;

// A variable a subroutine keeps for every call, as the body a constant function
// call runs makes it anew (LRM 13.4.3): how a reference to it names it, and its
// name and type. It starts at its type's
// value: the front end, whose value of a constant a type is built from, runs no
// static variable's initializer in a constant function call, and this body
// gives the same value.
struct SubroutineStatic {
  SubroutineStaticOrigin origin;
  std::string name;
  hir::TypeId type;
};

// Whether a constant function call may call `decl` (LRM 13.4.3): a function
// every formal of which brings a value in. The clause's other constraints are
// on the body, which the front end holds every constant call to, so a body
// breaking them is never one a constant call runs.
[[nodiscard]] auto AdmitsConstantCall(const hir::SubroutineDecl& decl) -> bool;
[[nodiscard]] auto AdmitsConstantCall(const hir::CalleeInterface& callee)
    -> bool;

// The variables a structural scope declares inside its procedural scopes, by
// the procedural scope each is written in (LRM 6.21). A variable records the
// procedural scope it is written in and a procedural scope lists no variable of
// the structural scope, so a subroutine finds its variables here.
class SubroutineStatics {
 public:
  explicit SubroutineStatics(const hir::StructuralScope& scope);

  // What `decl`, a subroutine of the scope, keeps for every call: each
  // variable declared inside the subroutine's own procedural scopes -- its
  // formals, its result and its statics, for a static one -- in the order the
  // scope declares them, named as `origin_of` says a reference names it.
  [[nodiscard]] auto Of(
      const hir::SubroutineDecl& decl,
      const std::function<SubroutineStaticOrigin(hir::StructuralDataObjectId)>&
          origin_of) const -> std::vector<SubroutineStatic>;

 private:
  const hir::StructuralScope* scope_;
  std::map<hir::ProceduralScopeId, std::vector<hir::StructuralDataObjectId>>
      declared_in_;
};

// States `code` as the callable `callable` of `unit`, and `accesses`, the
// record of what that code accesses where it has one, under the same callable.
void StateSubroutine(
    mir::CompilationUnit& unit, mir::CallableId callable,
    mir::CallableCode code, std::optional<mir::ConstantValue> accesses);

// Where a form of a method goes besides its own, for a method whose class took
// one: the callable the class took for it, and the code the class compiles,
// which holds it until it lands.
struct TakenForm {
  mir::CallableId callable;
  CompiledClassCode* compiled = nullptr;
};

// The form of a function a constant function call runs (LRM 13.4.3): a
// variable of its own for each of `made_anew`, and where it goes, which is
// beside the form returned where the class declaring the function took none.
struct ConstantForm {
  std::span<const SubroutineStatic> made_anew;
  std::optional<TakenForm> at;
};

// Lowers one procedural body -- a process, a method, a subroutine, a
// constructor -- into its callable code. What holds for the whole body sits
// here: where it lives, what it may name, where each of its vars keeps its
// storage. What differs between one point of the walk and another -- the block
// being written, the class in scope, the bindings a reference resolves against
// -- travels down the walk instead, so nothing here changes as the walk moves.
class ProcessLowerer {
 public:
  // What writes the body of a subroutine that states no statements of its own,
  // because what it runs follows from what it is. Everything else about the
  // body is as any subroutine's: its formals, what a `disable` of it ends, and
  // how it completes.
  using BodyWriter =
      std::function<diag::Result<void>(ProcessLowerer&, WalkFrame)>;

  // `enclosing_scope_lowerer` resolves every reference to a declaration of the
  // structural scope this body counts its hops from, and is null for a body
  // that counts from none -- a callable of a namespace unit, whose names
  // resolve against the unit rather than an instance. A method of a class the
  // scope declares counts from that scope like any body of it, reaching the
  // instance through what the object records rather than through `self`.
  // `callable_name` names the artifacts the body emits, never the declaration
  // the caller wraps this code in; that declaration's own name and visibility
  // are the caller's to attach, since what is produced here is code and not a
  // declaration. `owner_ctor_frame` carries the owner class into the body --
  // a frame naming no class is a namespace context, whose body has no `self`.
  // `scopes` is what each procedural scope of the declaration scope owns at run
  // time, and `statics` the cells this body keeps past an activation.
  ProcessLowerer(
      UnitLowerer& unit_lowerer,
      const StructuralScopeLowerer* enclosing_scope_lowerer,
      const hir::ProceduralBody& hir_body,
      std::optional<hir::StmtId> hir_root_stmt, WalkFrame owner_ctor_frame,
      const DeclaredScopes& scopes, std::span<const StaticCellBinding> statics,
      BodyWriter body_writer = {})
      : owner_(&unit_lowerer),
        enclosing_scope_lowerer_(enclosing_scope_lowerer),
        hir_body_(&hir_body),
        hir_root_stmt_(hir_root_stmt),
        owner_ctor_frame_(std::move(owner_ctor_frame)),
        scopes_(&scopes),
        // A body completes for no caller until it is lowered as one that does,
        // so this is the protocol every body starts with; lowering a subroutine
        // replaces it with the one its completion payload states.
        result_type_(unit_lowerer.Unit().builtins.coroutine_void),
        body_writer_(std::move(body_writer)) {
    // Where every cell this body keeps past an activation lives is settled
    // before the body lowers, so each one is bound here. Reaching a statement
    // the assertion control tasks select then binds nothing -- the walk carries
    // no part of the answer.
    for (const StaticCellBinding& binding : statics) {
      std::visit(
          Overloaded{
              [&](const AssertionControlCell& control) {
                controls_.emplace(control.assertion, binding);
              },
              // Only the assertion keeping it reaches it, at its own tick.
              [](const AttemptsTableCell&) {},
              [&](const SampledHistoryCell& kept) {
                kept_histories_.Add(
                    kept.call, kept.kept, binding.home, binding.cell_type);
              },
              [&](const CancellableBodyCell&) { cancellable_body_ = binding; },
              [&](const ProcessPositionCell&) { process_position_ = binding; },
              [&](const ProcessActivationCell&) {
                process_activation_ = binding;
              }},
          binding.of);
    }
  }

  // Lowers an entire HIR process (initial / final / always / always_ff /
  // always_comb / always_latch) into its code -- a coroutine body the caller
  // registers, and the record of what it accesses, where the run is told what
  // a process writes before it runs.
  auto Run(const hir::Process& src) -> diag::Result<ProcessCode>;

  // The record of what a body this lowering is for accesses (LRM 9.2.2.2.1),
  // `summary` saying what that is, read on what a body of `form` runs on: the
  // object, and what the class declaring the body keeps for one run on none;
  // nothing for a body of a namespace unit, which has no form.
  // `only_accesses_storage` says whether running the body does nothing beside
  // what `summary` states and what the functions it calls do.
  [[nodiscard]] auto SummaryOf(
      const hir::AccessSummary& summary, std::optional<CallableForm> form,
      bool only_accesses_storage) const -> diag::Result<mir::ConstantValue>;

  // Lowers a HIR subroutine declaration into its callable code. Binds each
  // formal where its lifetime puts it -- the parameter, a frame variable, its
  // promoted cell, or the static cell every call shares -- so references
  // resolve, then walks the body. A function with a non-void result closes with
  // a trailing `return` of the implicit result variable. What the body takes
  // ahead of its formals is `member_form`, as the class declaring it declares
  // it (LRM 8.6, 8.10); a subroutine of a namespace unit (LRM 26.3) is a member
  // of no class, has no form, and takes nothing. Deferred static initializers
  // are drained the same way as for a process body. A function's form a waited
  // evaluation calls is compiled for the callable `reporting_at` names where
  // the class declaring it took one, and otherwise added beside the form
  // returned; so is the form `constant` describes, for a function a constant
  // function call may call. The form returned is what every call names, as
  // `callable`, and enters the others by the report it is handed; the form a
  // waited evaluation calls reads the record of what `callable` accesses.
  auto Run(
      const hir::SubroutineDecl& src, mir::CallableId callable,
      std::optional<CallableForm> member_form,
      std::optional<TakenForm> reporting_at,
      std::optional<ConstantForm> constant) -> diag::Result<mir::CallableCode>;

  // The record of what the subroutine `src` accesses, which an implicit list
  // and what a process writes follow a call of it by without running it (LRM
  // 9.2.2.2.1), read on what a body of `member_form` runs on. A function has
  // one; a task, which no waited evaluation runs, and a constraint block have
  // none.
  [[nodiscard]] auto SubroutineAccessesOf(
      const hir::SubroutineDecl& src,
      std::optional<CallableForm> member_form) const
      -> diag::Result<std::optional<mir::ConstantValue>>;

  // Binds each of the constructor's formals -- an input where its lifetime puts
  // it, a `ref` as the reference it arrives as (LRM 13.5.2) -- appending the
  // parameter it arrives through to `params`. Split from body-statement
  // lowering so the caller can evaluate base-constructor arguments -- which LRM
  // 8.7 orders before the body and which may reference the ctor's formals -- in
  // the same procedural-var registry the body will use. An `output` or `inout`
  // formal is a compiler-bug invariant.
  void RegisterConstructorFormals(
      const hir::SubroutineDecl& ctor, const WalkFrame& frame,
      std::vector<mir::LocalId>& params);

  // Walks the body statements of the constructor `ctor` into
  // `frame.current_block`, assuming the formals have already been registered
  // and any base-call arguments the caller wants placed before them are already
  // in the block.
  auto LowerConstructorBodyInto(
      const hir::SubroutineDecl& ctor, const WalkFrame& frame)
      -> diag::Result<void>;

  // What a construction does first where it is handed a report (LRM 9.4.2):
  // it states the cells the constructor `ctor` says constructing reads, as the
  // record of what the construction accesses says, before what it reaches
  // through a handle is stated as it is reached. `report` is the parameter it
  // is handed it by.
  auto BuildConstructionReport(
      const hir::SubroutineDecl& ctor, const WalkFrame& frame,
      mir::LocalId report) -> diag::Result<void>;

  // Central expression dispatcher. One switch over `hir::Expr::data` routing
  // each kind to its per-family handler; handlers recurse through this
  // method, so sub-expressions reach `frame` through it. A capability-wrapper
  // leaf is dereferenced, so the result is a value-typed expression naming the
  // storage the wrapper stands for.
  auto LowerExpr(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<mir::Expr>;

  // The same expression where a part of it is reached: storage it names is
  // that place, unread, and any other expression is its value.
  auto LowerAsPlace(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<mir::Expr>;

  // A body a program runs evaluates what it computes as the program runs.
  using Domain = ConcreteDomain;
  [[nodiscard]] auto DomainAt(const WalkFrame& frame) const -> ConcreteDomain {
    return {owner_->Unit(), frame};
  }
  // The operand `id` read, and named, as the shared handlers recurse into it.
  auto LowerOperand(hir::ExprId id, WalkFrame frame)
      -> diag::Result<mir::Expr> {
    return LowerExpr(HirExprs().Get(id), std::move(frame));
  }
  auto LowerNamedOperand(hir::ExprId id, WalkFrame frame)
      -> diag::Result<mir::Expr> {
    return LowerAsPlace(HirExprs().Get(id), std::move(frame));
  }

  // The same expression where nothing reads its value: a statement, a loop's
  // initializer or step. A write is then the write alone.
  auto LowerIgnoredExpr(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<mir::Expr>;

  // Dispatcher for an expression named as a part rather than read: same
  // dispatch as `LowerExpr` but peeling rather than composing, so what comes
  // out is the place that owns the value and the descent that reaches the
  // part. A capability wrapper leaf flows out as the bare wrapper, which is
  // what a destination re-roots from and what a reference binds to. Nothing is
  // appended, so a construct that only names the part -- a wait, a join of
  // nets -- asks this.
  auto LowerAccessPath(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<AccessPath>;

  // The same part as the target of a write, with whatever the write names more
  // than once evaluated where the statement is reached.
  auto LowerLhsExpr(const hir::Expr& expr, WalkFrame frame)
      -> diag::Result<AccessPath>;

  // Evaluates each of `saved` once, in order, where `statement` stands, each
  // held in a binding of its own that a body made later reaches by capture:
  // what a procedural concurrent assertion saves where its statement is
  // reached (LRM 16.14.6.1), or a virtual interface one call reads more than
  // once.
  auto SaveValues(
      std::span<const hir::ExprId> saved, const WalkFrame& statement)
      -> diag::Result<std::vector<BoundExpr>>;

  // Central statement dispatcher. One switch over `hir::Stmt::data` routing
  // each kind to its per-family handler.
  auto LowerStmt(const hir::Stmt& stmt, WalkFrame frame)
      -> diag::Result<mir::Stmt>;

  [[nodiscard]] auto HirBody() const -> const hir::ProceduralBody& {
    return *hir_body_;
  }

  // Where execution enters the body, which its owner states rather than the
  // body itself. A body nothing enters from the top -- a scope's static
  // initializers, an assertion's action arms -- names none, so asking is a
  // caller bug rather than an empty answer.
  [[nodiscard]] auto HirRootStmt() const -> hir::StmtId {
    if (!hir_root_stmt_.has_value()) {
      throw InternalError(
          "ProcessLowerer::HirRootStmt: this body is entered at the statements "
          "its owner names, not from the top");
    }
    return *hir_root_stmt_;
  }

  // The expression arena of the body being lowered. The uniform sub-expression
  // accessor the context-free expression handler templates reach through; both
  // lowering pass classes expose it with the same shape so those templates bind
  // to either.
  [[nodiscard]] auto HirExprs() const
      -> const base::Arena<hir::Expr, hir::ExprId>& {
    return hir_body_->exprs;
  }

  // The pattern arena of the body being lowered, exposed with the same shape
  // on both pass classes for the same reason the expression arena is.
  [[nodiscard]] auto HirPatterns() const
      -> const base::Arena<hir::Pattern, hir::PatternId>& {
    return hir_body_->patterns;
  }

  [[nodiscard]] auto Owner() -> UnitLowerer& {
    return *owner_;
  }
  [[nodiscard]] auto Owner() const -> const UnitLowerer& {
    return *owner_;
  }

  // Whether this body stands in a structural scope it counts hops from.
  [[nodiscard]] auto HasEnclosingScope() const -> bool {
    return enclosing_scope_lowerer_ != nullptr;
  }

  // The lowering pass for the structural scope this body sits inside; its
  // registries resolve every reference to an enclosing-scope declaration (a
  // structural variable, a generate loop variable, a cross-unit reference, a
  // peer subroutine). Absent for a body that sits inside no structural scope
  // -- a class method or a package callable -- because the source forms
  // resolved through this pass are meaningless there: a class method reaches
  // its owner through `self`, and a package callable reaches its peers as
  // members of its namespace. Reaching this from such a body is a compiler
  // bug.
  [[nodiscard]] auto EnclosingScopeLowerer() const
      -> const StructuralScopeLowerer& {
    if (enclosing_scope_lowerer_ == nullptr) {
      throw InternalError(
          "ProcessLowerer::EnclosingScopeLowerer: this body counts its hops "
          "from no structural scope; a namespace unit replicates nothing, so a "
          "callable of one reaches its declarations through the namespace");
    }
    return *enclosing_scope_lowerer_;
  }

  // The time scope the body is declared in (LRM 3.14.2.2), which what it
  // waits for and reports is read in.
  [[nodiscard]] auto Resolution() const -> TimeResolution {
    return TimeScopeOf(*owner_, enclosing_scope_lowerer_);
  }

  // A statement whose meaning reaches one instance through a virtual
  // interface more than once -- a synchronous drive, whose target and landing
  // are both that instance's (LRM 14.16) -- evaluates the handle once, where
  // the statement is reached, and every reach of `handle` while the binding
  // stands is that one evaluation, `object`, as clang's code generation binds
  // an opaque value to what was emitted for it.
  class HeldInterfaceBinding {
   public:
    HeldInterfaceBinding(
        ProcessLowerer& process, hir::ExprId handle, mir::ExprId object)
        : process_(&process) {
      process_->held_interface_ =
          BoundHeldInterfaceEntry{.handle = handle, .object = object};
    }
    HeldInterfaceBinding(const HeldInterfaceBinding&) = delete;
    auto operator=(const HeldInterfaceBinding&)
        -> HeldInterfaceBinding& = delete;
    HeldInterfaceBinding(HeldInterfaceBinding&&) = delete;
    auto operator=(HeldInterfaceBinding&&) -> HeldInterfaceBinding& = delete;
    ~HeldInterfaceBinding() {
      process_->held_interface_.reset();
    }

   private:
    ProcessLowerer* process_;
  };

  // The object bound to the reach of `handle`, where a binding stands for it.
  [[nodiscard]] auto HeldInterfaceBoundTo(hir::ExprId handle) const
      -> std::optional<mir::ExprId> {
    if (!held_interface_.has_value() || held_interface_->handle != handle) {
      return std::nullopt;
    }
    return held_interface_->object;
  }

  void MapProceduralVar(
      hir::ProceduralVarId hir_id, ProceduralVarBinding binding) {
    bindings_.Define(hir_id, binding);
  }

  // The cell holding the control the assertion control tasks set for one
  // statement of this body (LRM 20.11), and that cell as the place a call on
  // it acts through, built in `frame`'s block.
  [[nodiscard]] auto ControlCellOf(hir::ControlledAssertionId assertion) const
      -> const StaticCellBinding&;
  // The function, a member of the scope's class, that an instance of a
  // concurrent assertion statement of this body calls as it matures (LRM
  // 16.14.6), with the values it saved; absent where nothing is owed for one.
  void SetMatures(
      hir::ControlledAssertionId assertion, mir::CallableId matures) {
    matures_.emplace(assertion, matures);
  }
  [[nodiscard]] auto MaturesBy(hir::ControlledAssertionId assertion) const
      -> std::optional<mir::CallableId> {
    const auto found = matures_.find(assertion);
    if (found == matures_.end()) return std::nullopt;
    return found->second;
  }
  [[nodiscard]] auto ControlPlace(
      const WalkFrame& frame, hir::ControlledAssertionId assertion) const
      -> mir::ExprId;

  // Whether an execution running `stmt`, a statement of this body, can come to
  // stand inside a named scope that `stmt` holds (LRM 9.6.2).
  [[nodiscard]] auto EntersNamedScope(hir::StmtId stmt) const -> bool;
  // The cell a `disable` finds the activations of this body through, of a body
  // that has a named scope.
  [[nodiscard]] auto CancellableBody() const -> const StaticCellBinding&;
  // The cell saying which of its named scopes this body, a static process's
  // that enters one, stands inside.
  [[nodiscard]] auto ProcessPosition() const -> const StaticCellBinding&;
  // The cell holding the activation this body, a static process's, is, where
  // it enters a named scope.
  [[nodiscard]] auto ProcessActivation() const
      -> const std::optional<StaticCellBinding>& {
    return process_activation_;
  }

  // Where the sampled value functions of this body keep the pieces of their
  // operands (LRM 16.9.3).
  [[nodiscard]] auto Histories() const -> const KeptHistories& {
    return kept_histories_;
  }

  // A `ref` formal `var`, declared `declared`: it names its actual's storage,
  // which reports its own writes (LRM 13.5.2), so it is the parameter itself,
  // of `type`, in `bindings`.
  auto DeclareReferenceFormal(
      CallableBindings& bindings, hir::ProceduralVarId var,
      const hir::ProceduralVarDecl& declared, mir::TypeId type) -> mir::LocalId;

  // Where the named var keeps its storage. Every var a reference can name is
  // bound before anything reads it -- a formal by the signature, any other by
  // its declaration -- so an unbound var is a reference reaching a declaration
  // the walk has not passed, which is a compiler bug rather than an answer.
  [[nodiscard]] auto LookupProceduralVar(hir::ProceduralVarId hir_id) const
      -> const ProceduralVarBinding& {
    const ProceduralVarBinding* binding = bindings_.Find(hir_id);
    if (binding == nullptr) {
      const std::optional<std::string>& name =
          hir_body_->procedural_vars.Get(hir_id).name;
      throw InternalError(
          std::format(
              "a reference to {} reaches it before its declaration has been "
              "passed",
              name.has_value() ? std::format("variable `{}`", *name)
                               : std::string{"a variable the lowering made"}));
    }
    return *binding;
  }

  // An activation scope is opened at block entry -- each promoted var's cell
  // and its handle are built then -- but a promoted var's binding must register
  // in HIR id order at its declaration like any other. So block entry leaves
  // the slot here and the declaration takes it back out, which is where the
  // binding lands in order.
  void RecordPendingActivation(
      hir::ProceduralVarId hir_id, PromotedVarBinding binding) {
    pending_activation_.insert_or_assign(hir_id, binding);
  }

  [[nodiscard]] auto TakePendingActivation(hir::ProceduralVarId hir_id)
      -> PromotedVarBinding {
    const auto it = pending_activation_.find(hir_id);
    if (it == pending_activation_.end()) {
      throw InternalError(
          "ProcessLowerer::TakePendingActivation: var was not opened into an "
          "activation scope");
    }
    const PromotedVarBinding binding = it->second;
    pending_activation_.erase(it);
    return binding;
  }

  // The owner class's constructor-time frame -- the base each body lowering
  // extends with its own block / bindings. Carries the outer-class context
  // (self pointer type, scope chain) so a body frame derived from it
  // resolves `self` to the owner. Body lowering does NOT write into this
  // frame's block; a static's declaration assignment is not an effect of the
  // body at all, and the caller performs it in the appropriate lifecycle phase
  // (Initialize for module-level bodies, the class constructor for SV-class
  // methods).
  [[nodiscard]] auto OwnerCtorFrame() const -> const WalkFrame& {
    return owner_ctor_frame_;
  }

  // What each procedural scope of the enclosing declaration scope owns at run
  // time. Borrowed for the body lowering's lifetime.
  [[nodiscard]] auto Scopes() const -> const DeclaredScopes& {
    return *scopes_;
  }

  // This body's own root scope. A task or function is a scope the source named
  // (LRM 23.9), so a body starts in one; a scope entered below replaces it.
  [[nodiscard]] auto RootScope() const -> const DeclaredScope& {
    return scopes_->Get(hir_body_->root_scope);
  }

  // `frame` inside this body's root scope, where the body's walk starts.
  [[nodiscard]] auto InRootScope(const WalkFrame& frame) const -> WalkFrame {
    return frame.WithScopeName(RootScope().name);
  }

  // How this body passes its result back, and the type the result is declared
  // at, which a return binds its value to as an actual is bound to a formal
  // (LRM 13.4.1).
  [[nodiscard]] auto ResultPassing() const -> Passing {
    return result_passing_;
  }
  [[nodiscard]] auto DeclaredResultType() const -> hir::TypeId {
    return declared_result_type_;
  }

  // Assembles the completion-payload value a `return` should carry in the
  // subroutine being lowered: the product of the function's explicit return
  // value (or its implicit result variable when a `return` supplies none)
  // followed by each `output` / `inout` formal. A subroutine always carries
  // one, a product of no components included, so the caller never decides
  // whether a return has a value; nullopt means the body is a process, which
  // completes for no caller. `explicit_value` is the result where the result
  // variable does not carry it -- a `return expr` operand, or the reference a
  // result passed back by reference starts at -- and absent otherwise. Reads
  // each variable where `frame` stands, the way any reference to it there
  // does.
  [[nodiscard]] auto BuildReturnPayload(
      const WalkFrame& frame, std::optional<mir::ExprId> explicit_value)
      -> std::optional<mir::ExprId>;

 private:
  // The frame a body of `src` is lowered in, in `code` and its `bindings`,
  // with what it takes ahead of its formals bound.
  auto EnterSubroutineBody(
      const hir::SubroutineDecl& src, std::optional<CallableForm> member_form,
      mir::CallableCode& code, CallableBindings& bindings)
      -> BoundImplicitParameters;

  // A form of the subroutine `src`: what it takes ahead of its formals, a
  // variable of its own for each of `made_anew`, its formals and its result,
  // then whatever `after_formals` adds to the parameters and to the frame the
  // body is lowered in, then the body.
  template <typename AfterFormals>
  auto LowerSubroutine(
      const hir::SubroutineDecl& src, std::optional<CallableForm> member_form,
      std::span<const SubroutineStatic> made_anew, AfterFormals after_formals)
      -> diag::Result<mir::CallableCode>;

  // What the form of a function a waited evaluation runs does first with the
  // report it is handed (LRM 9.4.2): it states the cells the text of the
  // function `callable` reads, as its record says, on what this form runs on,
  // and its body then states what it reaches through a handle as it reaches it.
  void BuildRecordingPrologue(
      const WalkFrame& frame, const mir::CallableCode& code,
      mir::CallableId callable, mir::LocalId report);

  // What the form every call runs does first: where it is handed a report, it
  // answers with what another of its forms answers for `params`, which are all
  // of its own -- `constant`, where the report is a constant function call's
  // and the function has that form, and otherwise `recording`, the form that
  // states what it reads, where the report is any other. A function with no
  // form for a constant function call runs as itself for one.
  void ForwardToOtherForms(
      const WalkFrame& frame, const mir::CallableCode& code,
      std::span<const mir::LocalId> params, mir::LocalId report,
      mir::DirectTarget recording, std::optional<mir::DirectTarget> constant);

  UnitLowerer* owner_;
  const StructuralScopeLowerer* enclosing_scope_lowerer_;
  const hir::ProceduralBody* hir_body_;
  std::optional<hir::StmtId> hir_root_stmt_;
  WalkFrame owner_ctor_frame_;
  // Owned by the enclosing declaration scope's lowerer; borrowed here for the
  // body lowering's lifetime.
  const DeclaredScopes* scopes_;
  base::SymbolTable<hir::ProceduralVarId, ProceduralVarBinding> bindings_;
  // The cell each controlled statement of the body was given, by its id.
  std::map<hir::ControlledAssertionId, StaticCellBinding> controls_;
  std::map<hir::ControlledAssertionId, mir::CallableId> matures_;
  // The cells each sampled value function of the body keeps its pieces in.
  KeptHistories kept_histories_;
  // What a `disable` of the body's named scopes finds its executions by.
  std::optional<StaticCellBinding> cancellable_body_;
  std::optional<StaticCellBinding> process_position_;
  std::optional<StaticCellBinding> process_activation_;

  // The result type of the body being lowered, set before its body walks. It
  // is the call protocol, so every return site reads what its completion
  // carries from it -- a body that completes for no caller carries nothing,
  // and one that completes for a caller carries its completion payload. What
  // fills that payload is the result variable, if the body has one, followed
  // by each output / inout formal.
  mir::TypeId result_type_;
  std::optional<hir::SubroutineVariable> result_var_;
  Passing result_passing_ = Passing::kByValue;
  hir::TypeId declared_result_type_;
  std::vector<hir::SubroutineVariable> output_vars_;
  // The parameter the body being lowered runs on, set as what it takes ahead
  // of its formals is bound; absent where it takes none.
  std::optional<mir::LocalId> runs_on_;
  BodyWriter body_writer_;

  std::map<hir::ProceduralVarId, PromotedVarBinding> pending_activation_;

  struct BoundHeldInterfaceEntry {
    hir::ExprId handle;
    mir::ExprId object;
  };
  std::optional<BoundHeldInterfaceEntry> held_interface_;
};

}  // namespace lyra::lowering::hir_to_mir
