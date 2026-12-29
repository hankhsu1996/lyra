#include "lyra/mir/closure_signature.hpp"

#include <cstddef>
#include <format>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir {

namespace {

// Whether `pointer` is a box: the one owner of what it points at.
auto IsBox(const PointerType& pointer) -> bool {
  switch (pointer.ownership) {
    case PointerOwnership::kUnique:
      return true;
    case PointerOwnership::kShared:
    case PointerOwnership::kBorrowed:
      return false;
  }
  throw InternalError("mir::IsBox: unknown PointerOwnership");
}

}  // namespace

auto ClosureReceiverType(
    const TypePool& types, ClosureId closure, support::ClosureKind kind)
    -> TypeId {
  const TypeId value = types.Intern(Type{ClosureType{.closure_id = closure}});
  const auto borrow = [&](support::Mutability mutability) {
    return types.Intern(
        Type{PointerType{
            .pointee = value,
            .ownership = PointerOwnership::kBorrowed,
            .mutability = mutability}});
  };
  switch (kind) {
    case support::ClosureKind::kFn:
      return borrow(support::Mutability::kReadOnly);
    case support::ClosureKind::kFnMut:
      return borrow(support::Mutability::kMutable);
    case support::ClosureKind::kFnOnce:
      return BoxOf(types, value);
  }
  throw InternalError("mir::ClosureReceiverType: unknown ClosureKind");
}

auto ClosureKindOf(const TypePool& types, const CallableCode& invoke)
    -> support::ClosureKind {
  if (!invoke.receiver.has_value()) {
    throw InternalError(
        "mir::ClosureKindOf: a closure's body is entered on no receiver -- "
        "please report this as a bug");
  }
  const auto* pointer =
      types.Get(invoke.locals.Get(*invoke.receiver).type).As<PointerType>();
  if (pointer == nullptr) {
    throw InternalError(
        "mir::ClosureKindOf: a closure's body is entered on something other "
        "than a pointer to the closure -- please report this as a bug");
  }
  switch (pointer->ownership) {
    case PointerOwnership::kUnique:
      return support::ClosureKind::kFnOnce;
    case PointerOwnership::kBorrowed:
      switch (pointer->mutability) {
        case support::Mutability::kReadOnly:
          return support::ClosureKind::kFn;
        case support::Mutability::kMutable:
          return support::ClosureKind::kFnMut;
      }
      throw InternalError("mir::ClosureKindOf: unknown mutability");
    case PointerOwnership::kShared:
      throw InternalError(
          "mir::ClosureKindOf: a closure's body is entered on a shared "
          "pointer to it -- please report this as a bug");
  }
  throw InternalError("mir::ClosureKindOf: unknown PointerOwnership");
}

auto ErasedTypeOf(const TypePool& types, const CallableCode& invoke) -> TypeId {
  std::vector<TypeId> params;
  params.reserve(invoke.params.size());
  for (const LocalId param : invoke.params) {
    params.push_back(invoke.locals.Get(param).type);
  }
  return types.Intern(
      Type{ErasedCallableType{
          .kind = ClosureKindOf(types, invoke),
          .params = std::move(params),
          .result = invoke.result_type}});
}

auto ClosureErasureOf(const TypePool& types, TypeId from, TypeId to)
    -> std::optional<ClosureErasure> {
  const Type& source = types.Get(from);
  const Type& destination = types.Get(to);
  std::optional<TypeId> closure;
  std::optional<TypeId> erased;
  if (const auto* box = destination.As<PointerType>()) {
    const auto* other = source.As<PointerType>();
    if (other != nullptr && IsBox(*box) && IsBox(*other) &&
        other->mutability == box->mutability) {
      closure = other->pointee;
      erased = box->pointee;
    }
  } else if (const auto* borrow = destination.As<ReferenceType>()) {
    const auto* other = source.As<ReferenceType>();
    if (other != nullptr && other->mutability == borrow->mutability) {
      closure = other->referent;
      erased = borrow->referent;
    }
  }
  if (!closure.has_value() || !types.Get(*erased).Is<ErasedCallableType>()) {
    return std::nullopt;
  }
  const auto* known = types.Get(*closure).As<ClosureType>();
  if (known == nullptr) {
    return std::nullopt;
  }
  return ClosureErasure{.closure = known->closure_id, .erased = *erased};
}

auto BorrowedClosureOf(const TypePool& types, TypeId type)
    -> const ClosureType* {
  const auto* pointer = types.Get(type).As<PointerType>();
  return pointer != nullptr && pointer->ownership == PointerOwnership::kBorrowed
             ? types.Get(pointer->pointee).As<ClosureType>()
             : nullptr;
}

auto ErasedCallableOf(const TypePool& types, TypeId type)
    -> const ErasedCallableType* {
  const Type& holder = types.Get(type);
  if (const auto* pointer = holder.As<PointerType>()) {
    return types.Get(pointer->pointee).As<ErasedCallableType>();
  }
  if (const auto* reference = holder.As<ReferenceType>()) {
    return types.Get(reference->referent).As<ErasedCallableType>();
  }
  return nullptr;
}

namespace {

// Whether a value of `type` hands closures or started bodies over.
auto HandsCallablesOver(const TypePool& types, TypeId type) -> bool {
  const Type& t = types.Get(type);
  if (const auto* run = t.As<MachineArrayType>()) {
    return HandsCallablesOver(types, run->element);
  }
  return t.Is<CoroutineType>() || BorrowedClosureOf(types, type) != nullptr ||
         ErasedCallableOf(types, type) != nullptr;
}

}  // namespace

auto CallableArgumentsOf(
    const TypePool& types, const Block& block, const CallExpr& call)
    -> std::vector<CallableArgument> {
  const std::optional<support::BuiltinFn> fn = DirectBuiltinFn(call);
  if (!fn.has_value()) {
    return {};
  }
  std::vector<ExprId> operands;
  for (const ExprId argument : call.arguments) {
    if (HandsCallablesOver(types, block.exprs.Get(argument).type)) {
      operands.push_back(argument);
    }
  }
  const support::RuntimeEntry entry = support::RuntimeEntryOf(*fn);
  const std::span<const support::CallableBounds> bounds = entry.callables.All();
  if (operands.size() != bounds.size()) {
    throw InternalError(
        std::format(
            "mir: a call of '{}' hands it {} operands handing it closures "
            "than it states -- please report this as a bug",
            entry.name, operands.size() > bounds.size() ? "more" : "fewer"));
  }
  std::vector<CallableArgument> handed;
  handed.reserve(operands.size());
  for (std::size_t i = 0; i < operands.size(); ++i) {
    handed.push_back(
        CallableArgument{.operand = operands[i], .bounds = bounds[i]});
  }
  return handed;
}

}  // namespace lyra::mir
