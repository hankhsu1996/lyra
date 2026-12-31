#include "lyra/mir_transform/alias_analysis.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir_transform/node_ref.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::mir_transform {

namespace {

// Whether a member of a value of `aggregate` lies where every other member
// does: a member of a union (LRM 7.3).
auto OverlaysSiblings(const mir::CompilationUnit& unit, mir::TypeId aggregate)
    -> bool {
  const std::optional<mir::RecordKind> kind =
      mir::RecordKindOf(unit, aggregate);
  if (!kind.has_value()) {
    return false;
  }
  switch (*kind) {
    case mir::RecordKind::kStruct:
      return false;
    case mir::RecordKind::kUnion:
    case mir::RecordKind::kTaggedUnion:
      return true;
  }
  throw InternalError("mir_transform: unknown record kind");
}

// Whether the entry `fn` only reaches a value or computes one: what a variable
// holds, an element of an array, and every operation over integral values.
auto IsComputation(support::BuiltinFn fn) -> bool {
  return fn == support::BuiltinFn::kGet || fn == support::BuiltinFn::kElement ||
         support::RuntimeEntryOf(fn).integral.has_value();
}

// Whether an element of an array is part of the object the array is part of.
enum class Elements : std::uint8_t { kLieInTheArray, kAreNotFollowed };

auto ObjectOf(
    const mir::CompilationUnit& unit, NodeRef place, Elements elements)
    -> std::optional<UnderlyingObject>;

// The object keeping what the wrapper at `wrapper` shows: the wrapper itself,
// and none for a reference, which shows what some other object keeps.
auto ObjectKeeping(
    const mir::CompilationUnit& unit, NodeRef wrapper, Elements elements)
    -> std::optional<UnderlyingObject> {
  const mir::Type& type = unit.types.Get(wrapper.Get().type);
  if (type.IsDeclaredBy(support::LibraryDecl::kVariableReference) ||
      type.IsDeclaredBy(support::LibraryDecl::kReferenceWrapper)) {
    return std::nullopt;
  }
  return ObjectOf(unit, wrapper, elements);
}

// The object what `pointer` refers to is part of.
auto ObjectReferredToBy(
    const mir::CompilationUnit& unit, NodeRef pointer, Elements elements)
    -> std::optional<UnderlyingObject> {
  const mir::Expr& expr = pointer.Get();
  if (const auto* read = std::get_if<mir::CopyExpr>(&expr.data)) {
    const std::optional<mir::LocalId> holder =
        mir::ReferencedLocal(pointer.At(read->place).Get().data);
    if (!holder.has_value()) {
      return std::nullopt;
    }
    return UnderlyingObject{
        .root = *holder, .through_pointer = true, .members = {}};
  }
  if (const mir::CallExpr* contents =
          mir::BuiltinCallOf(expr, support::BuiltinFn::kGet)) {
    return ObjectKeeping(
        unit, pointer.At(mir::ReceiverOf(*contents)), elements);
  }
  if (const mir::CallExpr* written = ReachesWritten(expr)) {
    return ObjectKeeping(unit, pointer.At(mir::ReceiverOf(*written)), elements);
  }
  const mir::CallExpr* element =
      mir::BuiltinCallOf(expr, support::BuiltinFn::kElement);
  if (element == nullptr) {
    return std::nullopt;
  }
  switch (elements) {
    case Elements::kLieInTheArray:
      return ObjectOf(unit, pointer.At(mir::ReceiverOf(*element)), elements);
    case Elements::kAreNotFollowed:
      return std::nullopt;
  }
  throw InternalError("mir_transform: unknown reading of an element");
}

auto ObjectOf(
    const mir::CompilationUnit& unit, NodeRef place, Elements elements)
    -> std::optional<UnderlyingObject> {
  const mir::Expr& expr = place.Get();
  if (const std::optional<mir::LocalId> local =
          mir::ReferencedLocal(expr.data)) {
    return UnderlyingObject{
        .root = *local, .through_pointer = false, .members = {}};
  }
  if (const auto* field = std::get_if<mir::FieldAccessExpr>(&expr.data)) {
    const NodeRef receiver = place.At(field->receiver);
    std::optional<UnderlyingObject> within = ObjectOf(unit, receiver, elements);
    if (within.has_value()) {
      within->members.push_back(
          MemberStep{
              .field = field->field,
              .overlays_siblings =
                  OverlaysSiblings(unit, receiver.Get().type)});
    }
    return within;
  }
  if (const auto* bits = std::get_if<mir::SliceExpr>(&expr.data)) {
    return ObjectOf(unit, place.At(bits->receiver), elements);
  }
  if (const auto* deref = std::get_if<mir::DerefExpr>(&expr.data)) {
    return ObjectReferredToBy(unit, place.At(deref->pointer), elements);
  }
  if (const mir::CallExpr* call = ReachesWritten(expr)) {
    return ObjectKeeping(unit, place.At(mir::ReceiverOf(*call)), elements);
  }
  return std::nullopt;
}

}  // namespace

auto ReachesWritten(const mir::Expr& expr) -> const mir::CallExpr* {
  for (const support::BuiltinFn reaching :
       {support::BuiltinFn::kDesignateWhole,
        support::BuiltinFn::kOpenForWrite}) {
    if (const mir::CallExpr* call = mir::BuiltinCallOf(expr, reaching)) {
      return call;
    }
  }
  return nullptr;
}

auto OnlyComputes(const mir::Expr& expr) -> bool {
  const mir::ExprData& data = expr.data;
  if (const auto* call = std::get_if<mir::CallExpr>(&data)) {
    const std::optional<support::BuiltinFn> fn = mir::DirectBuiltinFn(*call);
    return fn.has_value() && IsComputation(*fn);
  }
  return std::holds_alternative<mir::MachineBoolLiteral>(data) ||
         std::holds_alternative<mir::MachineIntLiteral>(data) ||
         std::holds_alternative<mir::ReferenceExpr>(data) ||
         std::holds_alternative<mir::CopyExpr>(data) ||
         std::holds_alternative<mir::UnaryExpr>(data) ||
         std::holds_alternative<mir::BinaryExpr>(data) ||
         std::holds_alternative<mir::CastExpr>(data) ||
         std::holds_alternative<mir::ConditionalExpr>(data) ||
         std::holds_alternative<mir::BlockExpr>(data) ||
         std::holds_alternative<mir::DerefExpr>(data) ||
         std::holds_alternative<mir::FieldAccessExpr>(data) ||
         std::holds_alternative<mir::SliceExpr>(data);
}

auto UnderlyingObjectOf(const mir::CompilationUnit& unit, NodeRef place)
    -> std::optional<UnderlyingObject> {
  return ObjectOf(unit, place, Elements::kAreNotFollowed);
}

auto UnderlyingObjectHolding(const mir::CompilationUnit& unit, NodeRef place)
    -> std::optional<UnderlyingObject> {
  return ObjectOf(unit, place, Elements::kLieInTheArray);
}

auto MayAlias(
    const UnderlyingObject& a, const UnderlyingObject& b,
    std::optional<mir::LocalId> receiver) -> bool {
  if (a.through_pointer != b.through_pointer) {
    const UnderlyingObject& through = a.through_pointer ? a : b;
    return through.root != receiver;
  }
  if (a.root != b.root) {
    return a.through_pointer;
  }
  for (std::size_t i = 0; i < a.members.size() && i < b.members.size(); ++i) {
    if (a.members[i].field != b.members[i].field) {
      return a.members[i].overlays_siblings;
    }
  }
  return true;
}

}  // namespace lyra::mir_transform
