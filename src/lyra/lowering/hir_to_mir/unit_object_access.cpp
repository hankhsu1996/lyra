#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"

#include <cstdint>
#include <expected>
#include <functional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/class_definition.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/path_select.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A borrowed pointer to an object of the scope class `scope_class` records.
auto ObjectPointerOf(UnitLowerer& unit_lowerer, hir::ScopeClassId scope_class)
    -> mir::TypeId {
  return unit_lowerer.Unit().types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit_lowerer.UnitObjectType(scope_class),
          .ownership = mir::PointerOwnership::kBorrowed}});
}

// The block of a loop generate a hierarchical name reaches, asked of
// `blocks`, the member holding the loop's blocks, by `position`, the machine
// integer the name's select evaluates to (LRM 23.6, 27.4): as a scope of the
// design hierarchy, which the caller views as the class it knows the block to
// be. Which block that is was settled by the object running the loop.
auto ReachLoopBlock(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId blocks,
    mir::ExprId position) -> mir::ExprId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = support::BuiltinFn::kLoopBlocksAt, .receiver = blocks},
          {position}, unit.builtins.scope_ptr));
}

// The field of the scope class `scope_class` records, on the object `object`
// points at, at the place `place_of` reads out of where this unit's record of
// the class laid out what its scope published. The access names the class, so
// the object is reached as one of it: a set of objects holds each as the scope
// every one of them is, and which class this one is, is what the route stated
// by naming the class here.
template <typename PlaceOf>
auto AccessPublishedSlot(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    hir::ScopeClassId scope_class, PlaceOf place_of) -> mir::ExprId {
  const ScopeClassLayout& record = unit_lowerer.ScopeClassLayoutOf(scope_class);
  const mir::FieldId slot = place_of(record.published);
  const mir::ExprId of_class =
      ObjectAs(block, object, ObjectPointerOf(unit_lowerer, scope_class));
  return block.Add(
      mir::MakeFieldAccessExpr(
          BuildObjectDeref(unit_lowerer.Unit(), block, of_class),
          mir::ClassFieldTarget{.owner = record.cls, .slot = slot},
          record.field_types[slot.value]));
}

// The same field, addressed.
template <typename PlaceOf>
auto AddressPublishedSlot(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    hir::ScopeClassId scope_class, PlaceOf place_of) -> mir::ExprId {
  const mir::ExprId access =
      AccessPublishedSlot(unit_lowerer, block, object, scope_class, place_of);
  return block.Add(
      mir::Expr{
          .data = mir::AddressOfExpr{.operand = access},
          .type = unit_lowerer.Unit().types.Intern(
              mir::Type{mir::PointerType{
                  .pointee = block.Get(access).type,
                  .ownership = mir::PointerOwnership::kBorrowed}})});
}

// Whether `member` is an interface port, which holds what it stands for only
// once the scope around the one declaring it has connected it (LRM 25.3).
auto NamesInterfacePort(
    const hir::CompilationUnit& unit, const hir::PublishedMemberRef& member)
    -> bool {
  return std::holds_alternative<hir::InterfacePortStorage>(
      unit.scope_classes.Signature(member.scope_class)
          .members.Get(member.member)
          .storage);
}

// The rest of reaching the instance a virtual interface holds, given the handle
// already lowered into `steps`: the handle evaluated once, checked to hold an
// instance, and yielded.
auto ReachHeldInterface(
    mir::CompilationUnit& unit, BlockBuilder& steps, mir::Expr handle)
    -> mir::Expr {
  mir::Builder body = steps.Body();
  // The handle is tested and then reached through, and the source wrote it
  // once.
  const mir::ExprId held =
      EvaluatedOnce(steps.Frame(), body.Add(std::move(handle)));
  const mir::ExprId present = body.Add(
      mir::Expr{
          .data = mir::CastExpr{.operand = held},
          .type = unit.builtins.machine_bool});
  mir::AppendRunTimeCheck(
      unit, body, present,
      base::DiagMessage("use of a null virtual interface").TakeText());
  return steps.Build(held);
}

}  // namespace

auto ReadPublishedMember(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    hir::ScopeClassId scope_class, hir::PublishedMemberId member)
    -> mir::ExprId {
  return AddressPublishedSlot(
      unit_lowerer, block, object, scope_class,
      [&](const PublishedScopeLayout& layout) {
        return layout.members.Get(member);
      });
}

auto ReachPublishedLoop(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    hir::ScopeClassId scope_class, hir::PublishedLoopId loop) -> mir::ExprId {
  return AddressPublishedSlot(
      unit_lowerer, block, object, scope_class,
      [&](const PublishedScopeLayout& layout) {
        return layout.loops.Get(loop);
      });
}

auto ReachPublishedDisableTarget(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    const hir::PublishedDisableTargetLeaf& leaf) -> mir::ExprId {
  return AddressPublishedSlot(
      unit_lowerer, block, object, leaf.scope_class,
      [&](const PublishedScopeLayout& layout) {
        return layout.disable_targets.Get(leaf.target);
      });
}

auto WithPortBound(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    hir::PublishedMemberId port) -> mir::ExprId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = support::BuiltinFn::kWithPortBound,
              .receiver = BuildObjectDeref(unit, block, object)},
          {mir::BuildMachineCount(unit, block, port.value)},
          unit.builtins.scope_ptr));
}

auto ClaimPortConnection(
    const UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId instance,
    hir::PublishedMemberId port) -> mir::ExprId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  return block.Add(
      mir::MakeRuntimeCall(
          unit, block,
          mir::Direct{.target = support::BuiltinFn::kClaimPortConnection},
          {ObjectAs(block, instance, unit.builtins.scope_ptr),
           mir::BuildMachineCount(unit, block, port.value)},
          unit.builtins.machine_bool));
}

auto StepThroughPublished(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    const hir::PublishedScopeRef& names, std::span<const std::uint32_t> selects,
    const SelectEvaluator& evaluate_select) -> diag::Result<mir::ExprId> {
  const auto selected = [&](mir::ExprId held) {
    return ApplyInstanceSelects(
               unit_lowerer, block,
               ReachedObject{.expr = held, .type = block.Get(held).type},
               selects)
        .expr;
  };
  return std::visit(
      Overloaded{
          [&](const hir::PublishedMemberRef& member)
              -> diag::Result<mir::ExprId> {
            return selected(AccessPublishedSlot(
                unit_lowerer, block,
                NamesInterfacePort(unit_lowerer.Hir(), member)
                    ? WithPortBound(unit_lowerer, block, object, member.member)
                    : object,
                member.scope_class, [&](const PublishedScopeLayout& layout) {
                  return layout.members.Get(member.member);
                }));
          },
          // A loop's block is asked of the loop's member by the value the
          // select evaluates to, since which block that is was settled by the
          // object running the loop, and is viewed as the class it was
          // published as.
          [&](const hir::PublishedGenerateLoopRef& loop)
              -> diag::Result<mir::ExprId> {
            const mir::ExprId blocks = AccessPublishedSlot(
                unit_lowerer, block, object, loop.scope_class,
                [&](const PublishedScopeLayout& layout) {
                  return layout.loops.Get(loop.loop);
                });
            auto position = evaluate_select(loop.position);
            if (!position) return std::unexpected(std::move(position.error()));
            const mir::ExprId reached =
                ReachLoopBlock(unit_lowerer, block, blocks, *position);
            return ObjectAs(
                block, reached,
                ObjectPointerOf(unit_lowerer, loop.result_class));
          },
          // What a construct building at most one block built holds the base
          // every block of it extends, so the block reached is viewed as the
          // class it was published as.
          [&](const hir::PublishedGenerateBlockRef& chosen)
              -> diag::Result<mir::ExprId> {
            const mir::ExprId held = AccessPublishedSlot(
                unit_lowerer, block, object, chosen.scope_class,
                [&](const PublishedScopeLayout& layout) {
                  return layout.choices.Get(chosen.choice);
                });
            return ObjectAs(
                block, held,
                ObjectPointerOf(unit_lowerer, chosen.result_class));
          }},
      names);
}

void ForEachScopeOfClass(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ScopeClassId scope_class,
    const std::function<void(const WalkFrame&, mir::ExprId)>& visit) {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId machine = unit.builtins.machine_int64;
  const auto asked = [&](mir::Builder at, support::BuiltinFn entry,
                         std::vector<mir::ExprId> rest, mir::TypeId type) {
    std::vector<mir::ExprId> arguments{BuildDefinitionRead(
        unit, at, unit_lowerer.ScopeClassIdentity(scope_class))};
    arguments.insert(arguments.end(), rest.begin(), rest.end());
    return at.Add(
        mir::MakeRuntimeCall(
            unit, at, mir::Direct{.target = entry}, std::move(arguments),
            type));
  };
  const mir::ExprId count =
      asked(block, support::BuiltinFn::kScopesOfClassCount, {}, machine);
  const mir::LocalId position = frame.bindings->DeclareAnonymous(machine);

  mir::Block body;
  mir::Builder body_block = block.Into(body);
  const WalkFrame at = frame.WithBlock(&body);
  visit(
      at,
      asked(
          body_block, support::BuiltinFn::kScopeOfClassAt,
          {body_block.ReadLocal(position, machine)}, unit.builtins.scope_ptr));
  block.AppendStmt(BuildRepeatLoopStmt(
      unit, frame, count, position, block.AddScope(std::move(body))));
}

auto InterfaceValueOf(
    mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    mir::TypeId type) -> mir::Expr {
  // The reference holds the address of the instance's object, as the class the
  // reference's type names.
  const mir::ExprId address = ObjectAs(
      block, object,
      unit.types.Intern(
          mir::Type{mir::PointerType{
              .pointee =
                  unit.types.Get(type).Get<mir::UnmanagedRefType>().pointee,
              .ownership = mir::PointerOwnership::kBorrowed}}));
  return mir::Expr{.data = mir::CastExpr{.operand = address}, .type = type};
}

auto HeldInterfaceObject(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::InterfaceInstanceAccessExpr& access)
    -> diag::Result<mir::ExprId> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  BlockBuilder steps(frame);
  auto handle_or =
      lowerer.LowerExpr(lowerer.HirExprs().Get(access.handle), steps.Frame());
  if (!handle_or) return std::unexpected(std::move(handle_or.error()));
  mir::Builder block = frame.Builder();
  mir::ExprId reached = BuildObjectPointer(
      unit, block,
      block.Add(ReachHeldInterface(unit, steps, *std::move(handle_or))));
  const SelectEvaluator evaluate_select = EvaluateSelectsIn(lowerer, frame);
  for (const hir::PublishedStep& step : access.steps) {
    auto next = StepThroughPublished(
        lowerer.Owner(), block, reached, step.names, step.selects,
        evaluate_select);
    if (!next) return std::unexpected(std::move(next.error()));
    reached = *next;
  }
  return reached;
}

auto ScopeAtRouteEnd(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    hir::RoutedObjectRefId id) -> mir::ExprId {
  return ObjectAs(
      frame.Builder(), lowerer.EnclosingScopeLowerer().RouteEnd(frame, id),
      lowerer.Owner().Unit().builtins.scope_ptr);
}

}  // namespace lyra::lowering::hir_to_mir
