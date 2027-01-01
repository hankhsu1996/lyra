#pragma once

#include <optional>
#include <span>
#include <string>
#include <utility>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::mir {

// The code of a callable: a signature, and a body where this declaration also
// defines it. The binding arena is the callable's, not a per-block one:
// `locals` holds every activation local and parameter of the whole body, and a
// `LocalRef` resolves against it directly, with no hops. `params` is a prefix
// of `locals` in signature order; for an instance callable `params[0]` is the
// receiver, absent for a static one. `result_type` is the call protocol -- a
// coroutine type for a time-consuming task or process, a value or void type for
// a zero-time function -- carrying the completion payload.
//
// An absent `body` is a declaration this program does not define: a DPI-C
// import, whose definition the user's C provides (LRM 35.4), or a pure virtual
// method, which the deriving class supplies (LRM 8.21). It is distinct from a
// present but empty body, which is a legal definition that does nothing (LRM
// 8.21 note), and the distinction is the presence of the body itself -- no tag
// restates it.
//
// A closure's invoke body has no `params[0]` receiver in its signature; instead
// its `locals[0]` is the closure receiver, a borrow of the closure or the box
// it was made in as the closure's kind says, and a captured binding is read as
// a field access over it. A directly invoked
// callable receives every parameter from the caller; a closure binds its
// captured fields at construction and supplies the per-invocation `params` at
// each call. A backend reads each binding's name and type from `locals`.
struct CallableCode {
  std::vector<LocalId> params;
  // The binding the body reaches its object through, absent for a body entered
  // on no object -- a static method (LRM 8.10) or a function of the unit's
  // namespace. Where it is a parameter it is the first; a closure's is its
  // `locals[0]` and no parameter at all.
  std::optional<LocalId> receiver;
  TypeId result_type;
  base::Arena<LocalDecl, LocalId> locals;
  // What the source called the locals it declared. A local the lowering added
  // for its own working takes no part, so what a reader sees named is what the
  // design wrote.
  std::vector<NamedLocal> named_locals;
  std::optional<Block> body;
  // The piece of source the body as a whole was lowered from, which what runs
  // around its statements -- entering it, suspending, ending what it holds on
  // every way out -- stands at, and so does whatever fails in the body that no
  // node locates, as rustc's MIR body carries a span of its own; no span where
  // it was lowered from none.
  source::SpanId span{};
  // Where the body was called, for a body that reports a failure of the
  // design at its caller rather than at its own lines -- rustc's
  // `track_caller` -- which is a body of the tool's own text, or one generated
  // for a type's operation that can report: the parameter its caller hands it,
  // last among the parameters, or, for a closure built in such a body, a local
  // holding what the closure captured of it. Every call the body makes to
  // something that reports there hands this on. Absent for a body that reports
  // at its own lines.
  std::optional<LocalId> caller_location;
  // Where the text supplied to the unit's definition from outside it lies for
  // the object, for a closure built in a body of the unit's own scope: a local
  // holding what the closure captured of the object's member, read ahead of
  // every statement, since the closure reaches its object through what it
  // captured. A body entered on the object reads the member through its
  // receiver, and holds none.
  std::optional<LocalId> supplied_positions;
  // Whether a call of the callable can be unwound out of, as clang's exception
  // specification, rustc's `fn_can_unwind` and LLVM's `nounwind` say it. One
  // that cannot promises that no unwind leaves it, which the unit's
  // verification holds its body to and a C++ target spells `noexcept`.
  bool can_unwind = true;
  // Whether every call of the callable stays a call, as rustc's
  // `inline(never)`, clang's `noinline` and LLVM's `noinline` say it. One
  // that seldom runs is stated so, since repeating it at each call would grow
  // every caller by steps it does not take.
  bool never_inline = false;
  // Whether the callable is a thunk, as clang says of a function that only
  // adjusts how another is entered and as rustc's shims are: it reaches the
  // code the design wrote and enters it with what it was handed, does nothing
  // before or after, and answers what that call answers. The one invocation the
  // source wrote has its formals in that code (LRM 13.5.1), so a thunk has none
  // of its own: each value it is handed goes on as it came, under a move. One
  // whose result is a coroutine hands back the execution that code's call
  // answered and is no coroutine itself.
  bool is_thunk = false;
  // Whether calling the callable again on the same object, with nothing it
  // reads changed by anyone else, does nothing anyone could observe, which is
  // what C23 (6.7.13) calls an idempotent evaluation. Unset says nothing.
  bool is_idempotent = false;

  // A code skeleton for a callable this program defines, lowered from
  // `lowered_from`: the body starts present and empty, ready for a builder to
  // append to. A bodyless form leaves `body` default-constructed instead, so
  // the safe default is the one whose mistake is loud -- a builder that forgets
  // this trips over the missing body at once, where a builder that forgot to
  // clear an always-present body would silently publish an empty definition.
  [[nodiscard]] static auto Defined(source::SpanId lowered_from)
      -> CallableCode {
    CallableCode code{};
    code.body.emplace();
    code.span = lowered_from;
    return code;
  }

  // A local the source declared, which the body answers by the identifier the
  // source wrote, and a local the lowering keeps for its own working, which
  // nothing answers. Two calls rather than one with an optional, so a site says
  // which it is building at the moment it builds it.
  auto AddNamedLocal(std::string name, TypeId type) -> LocalId {
    const LocalId id = locals.Add(LocalDecl{.type = type});
    named_locals.push_back(NamedLocal{.name = std::move(name), .local = id});
    return id;
  }

  auto AddLocal(TypeId type) -> LocalId {
    return locals.Add(LocalDecl{.type = type});
  }

  // Whether a caller enters the body with its object as the first argument.
  // Having a receiver is not enough: a closure reaches its own through a local,
  // and a body handed a scope narrows it into its receiver itself.
  [[nodiscard]] auto TakesReceiver() const -> bool {
    return !params.empty() && receiver.has_value() &&
           params.front() == *receiver;
  }

  // The parameters a caller supplies beyond the object the body is entered on:
  // every parameter, less a receiver the signature takes.
  [[nodiscard]] auto ParamsAfterReceiver() const -> std::span<const LocalId> {
    return std::span(params).subspan(TakesReceiver() ? 1 : 0);
  }

  // The body of a callable this program defines. A builder that is filling a
  // body in has already established that there is one, so reaching a missing
  // body here is a lowering that lost track of which form it was building.
  [[nodiscard]] auto Body() -> Block& {
    if (!body.has_value()) {
      throw InternalError("CallableCode::Body: this callable has no body");
    }
    return *body;
  }

  [[nodiscard]] auto Body() const -> const Block& {
    if (!body.has_value()) {
      throw InternalError("CallableCode::Body: this callable has no body");
    }
    return *body;
  }
};

}  // namespace lyra::mir
