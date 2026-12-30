#pragma once

#include <optional>
#include <span>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/passing.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::hir {
struct SubroutineDecl;
}  // namespace lyra::hir

namespace lyra::lowering::hir_to_mir {

class ExprLowerer;
class UnitLowerer;

// The type a call to a subroutine yields, which is how the call states its
// protocol: enabling a task produces a coroutine, because control returns to
// the enabler only once the task completes (LRM 13.3), while calling a function
// produces its result directly. Every call site types its call through here so
// that whether a callee suspends its caller is readable from the call's type
// rather than re-decided wherever the call is built.
auto SubroutineCallType(
    const mir::CompilationUnit& unit, hir::SubroutineKind kind,
    mir::TypeId result_type) -> mir::TypeId;

// The type a call hands its caller: the product of the values the callee
// completes with -- its return value, if it has one, followed by each `output`
// / inout value in declaration order (LRM 13.5). It is a product however many
// they are, so that a caller projects each the same way, and `void` where there
// are none, which no caller has anything to hold of.
auto CompletionPayloadType(
    const mir::CompilationUnit& unit,
    const std::vector<mir::TypeId>& components) -> mir::TypeId;

// What a call typed `call_type` completes with: the payload of the coroutine a
// task's call produces, or what a function's yields.
auto CompletionOf(const mir::CompilationUnit& unit, mir::TypeId call_type)
    -> mir::TypeId;

// Where a completion carries the callee's result: ahead of every component a
// formal receives (LRM 13.5), which is the order the layout is built in. A
// caller reading a result names this rather than spelling the position again.
inline constexpr base::ComponentIndex kCompletionResult{0};

// Reads one payload component out of a completion value bound to `completion`.
auto ProjectCompletionComponent(
    mir::Builder block, mir::LocalId completion, mir::TypeId payload_type,
    base::ComponentIndex index, mir::TypeId component_type) -> mir::ExprId;

// Where one payload component lands: the lvalue the call named for it, bound
// where the call is written so the store reaches what the call named rather
// than what a re-evaluation of the actual would reach (LRM 13.5).
struct CompletionWriteback {
  Lvalue target;
  base::ComponentIndex component;
  mir::TypeId type;
};

// The value `call`, a call of `block`, completes with: what the coroutine it
// produces yields once awaited, and the call's own value otherwise (LRM 13.3).
auto CompletedValue(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId call)
    -> mir::ExprId;

// What a call completed with, of type `payload_type`, bound to a local of the
// block that made the call. A callee completing with nothing leaves none.
struct BoundCompletion {
  std::optional<mir::LocalId> local;
  mir::TypeId payload_type;

  // The local, asked for only of a callee that completes with something.
  [[nodiscard]] auto Local() const -> mir::LocalId;
};

// Runs a call in the block `frame` is writing, then writes each component it
// completes with to the lvalue its writeback names. Yields the completion,
// which a caller reads its own result component from. `lowerer` lowers the code
// that wrote the call.
auto BindCompletion(
    ExprLowerer& lowerer, const WalkFrame& frame, mir::Expr call,
    std::span<const CompletionWriteback> writebacks)
    -> diag::Result<BoundCompletion>;

// One formal as a completion is derived from it: how the call transfers it,
// what type it carries, and the type its declaration states, which bounds the
// queues it holds (LRM 7.10.5). Both HIR spellings of a callee's formals -- a
// declaration's own, and the interface a by-name reference records -- normalize
// to this, so one rule derives every completion.
struct CalleeFormal {
  hir::ParamDirection direction = hir::ParamDirection::kInput;
  mir::TypeId type{};
  hir::TypeId source_type{};
};

// The completion a callee hands back. `components` is the ordered product it
// completes with: the result, when it has one, then whatever each formal
// receives (LRM 13.5). Each formal states the component position it receives,
// absent when it receives none -- so a consumer reads a position rather than
// counting its way to one, and a completion of no components needs no one to
// ask whether there are any.
struct CompletionLayout {
  struct Formal {
    hir::ParamDirection direction = hir::ParamDirection::kInput;
    mir::TypeId type{};
    hir::TypeId source_type{};
    std::optional<base::ComponentIndex> component;
  };
  std::vector<Formal> formals;
  std::vector<mir::TypeId> components;
};

// Derives the completion from a callee's interface. This is the sole statement
// of which formals hand a value back: `output` and `inout` do at return, while
// `input` only passes one in and `ref` / `const ref` alias the caller's own
// storage, which the callee has already written.
auto BuildCompletionLayout(
    const std::vector<CalleeFormal>& formals,
    std::optional<mir::TypeId> result_type) -> CompletionLayout;

// The type a value of `value_type` has where it is passed as `passing` says:
// the value type itself by value, and by reference a reference to it, a live
// alias of storage that exists elsewhere (LRM 13.5.2). This is the sole
// statement of what a reference to a value is, for a parameter and for a
// result alike.
auto PassedTypeOf(
    const mir::CompilationUnit& unit, mir::TypeId value_type, Passing passing)
    -> mir::TypeId;

// The type a formal carries as a parameter of the callable, or nothing where it
// is no parameter at all: what its direction passes in, which for an `output`
// is nothing, since it takes nothing in and its variable's final value rides
// the completion instead (LRM 13.5). This is the sole statement of which
// formals are parameters, so a definition and the prototype it implements
// cannot declare different parameter lists.
auto ParamTypeOf(
    const mir::CompilationUnit& unit, mir::TypeId value_type,
    hir::ParamDirection direction) -> std::optional<mir::TypeId>;

// The parameter a subroutine takes after its formals: where a call of a
// function is to report what it reads (LRM 9.4.2), which an ordinary call hands
// none of. A task is never called from an expression a wait watches, so it
// takes none. This is the sole statement of which subroutines take one, so a
// definition, its prototype and every call agree.
auto ReportParamTypeOf(
    const mir::CompilationUnit& unit, hir::SubroutineKind kind)
    -> std::optional<mir::TypeId>;

// The one parameter a constraint block takes: the problem of the call of
// `randomize()` it states its constraints to (LRM 18.5), as a reference to it,
// which no other subroutine takes. This is the sole statement of it, so a
// block, its prototype and every call of it agree.
auto ConstraintProblemParamTypeOf(
    const mir::CompilationUnit& unit, hir::SubroutineKind kind)
    -> std::optional<mir::TypeId>;

// A subroutine declaration's formals, read into the shape a completion derives
// from.
auto CalleeFormalsOf(UnitLowerer& unit_lowerer, const hir::SubroutineDecl& decl)
    -> std::vector<CalleeFormal>;

// The same, for a callee this unit has no declaration of, read off the
// interface a call recomputed for it.
auto CalleeFormalsOf(
    UnitLowerer& unit_lowerer, const hir::CalleeInterface& interface)
    -> std::vector<CalleeFormal>;

// The formals a construction of the class `cls` is entered with (LRM 8.7),
// read off its declaration, whichever unit defines it.
auto ConstructorFormalsOf(UnitLowerer& unit_lowerer, hir::ClassId cls)
    -> std::vector<CalleeFormal>;

// The type a call to `decl` yields: its completion under the protocol its kind
// states. This is the one reading of a declaration every consumer of its
// interface goes through, so a definition, the prototype it implements, and
// every call site cannot state different interfaces.
auto SubroutineCallTypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutineDecl& decl) -> mir::TypeId;

// The same, for a callee this unit has no declaration of, read off what its
// unit published of it.
auto SubroutineCallTypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutinePrototype& published)
    -> mir::TypeId;

// Declares, last of `params`, the parameter a body reporting a failure of the
// design at its caller is handed where it was called, and states it as the
// body's caller location, where `reports_at_caller` says the body is one.
void DeclareCallerLocation(
    const mir::CompilationUnit& unit, bool reports_at_caller,
    CallableBindings& bindings, mir::CallableCode& code,
    std::vector<mir::LocalId>& params);

// `decl` as a method of an object `self` points at that declares it and leaves
// it to what extends it (LRM 8.21): its receiver, its parameters and what a
// call of it yields, with no body.
auto PrototypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutineDecl& decl,
    mir::TypeId self) -> mir::CallableCode;

// The same, for a subroutine read off what its unit published rather than off
// its declaration, and with no receiver where it is entered on no object.
auto PrototypeOf(
    UnitLowerer& unit_lowerer, const hir::SubroutinePrototype& published,
    std::optional<mir::TypeId> self) -> mir::CallableCode;

}  // namespace lyra::lowering::hir_to_mir
