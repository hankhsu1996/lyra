#include "lyra/lowering/hir_to_mir/object_change.hpp"

#include <optional>

#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A call to an entry acting on the object `object` reaches. The entry is handed
// the value reaching it, so where that is named where it lies -- the running
// method's own object, a handle held in a variable -- it is read.
auto Call(
    const mir::CompilationUnit& unit, mir::Builder block, support::BuiltinFn fn,
    std::optional<mir::CallPart> part, mir::ExprId object, mir::TypeId type)
    -> mir::ExprId {
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = fn, .part = part},
          {block.AsValue(unit.types, object)}, type));
}

}  // namespace

auto ObjectEventSourceOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object)
    -> mir::ExprId {
  return Call(
      unit, block, support::BuiltinFn::kObjectEventSource, std::nullopt, object,
      mir::ErasedPointer(unit.types, support::Mutability::kMutable));
}

auto PropertyStorage(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    const mir::ClassFieldTarget& property, mir::TypeId type) -> mir::Expr {
  return mir::MakeFieldAccessExpr(
      BuildObjectDeref(unit, block, object), property, type);
}

auto OpenObjectWrite(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId receiver)
    -> mir::ExprId {
  return block.Add(
      mir::MakeCallExpr(
          mir::Construct{}, {block.AsValue(unit.types, receiver)},
          mir::LibraryTypeOf(
              unit.types, support::LibraryDecl::kObjectWrite,
              mir::ObjectReachedThrough(
                  unit.types, block.Get(receiver).type))));
}

auto PropertyReference(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId receiver,
    const mir::ClassFieldTarget& property, mir::TypeId type) -> mir::ExprId {
  const mir::TypeId reference = mir::VariableReferenceTo(
      unit.types, support::LibraryDecl::kVariableReference, type,
      support::Mutability::kMutable);
  return Call(
      unit, block, support::BuiltinFn::kReferProperty, property, receiver,
      reference);
}

}  // namespace lyra::lowering::hir_to_mir
