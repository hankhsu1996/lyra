#include "lyra/lowering/ast_to_hir/expression/virtual_interface.hpp"

#include <expected>
#include <optional>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/expression/references.hpp"
#include "lyra/lowering/ast_to_hir/expression/view_names.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// An interface the held instance instantiates, reached as a whole.
struct HeldInstance {
  hir::InterfaceInstanceAccessExpr access;
  hir::ScopeClassId scope_class;
};

// A variable or net of the held instance, or of one it instantiates, or a name
// a view of one of them gives to storage.
struct HeldMember {
  hir::InterfaceMemberAccessExpr access;
  hir::TypeId type;
};

// A name a view of the held instance, or of one it instantiates, computes.
struct HeldComputedName {
  hir::InterfaceInstanceAccessExpr instance;
  hir::ScopeClassId scope_class;
  hir::PublishedViewNameId name;
};

// What a name reaches on the instance a virtual interface holds.
using ReachedThroughHandle =
    std::variant<HeldInstance, HeldMember, HeldComputedName>;

// The member `member` the scope class `scope_class` published, of `instance`.
auto HeldMemberOf(
    const UnitLowerer& unit_lowerer, hir::InterfaceInstanceAccessExpr instance,
    hir::ScopeClassId scope_class, hir::PublishedMemberId member)
    -> HeldMember {
  return HeldMember{
      .access =
          hir::InterfaceMemberAccessExpr{
              .instance = std::move(instance),
              .scope_class = scope_class,
              .component = member},
      .type = unit_lowerer.Unit()
                  .scope_classes.Signature(scope_class)
                  .members.Get(member)
                  .type};
}

auto HeldMemberExpr(HeldMember held, source::SpanId span) -> hir::Expr {
  return hir::Expr{
      .type = held.type, .data = std::move(held.access), .span = span};
}

// The instance `access` reaches, named again by the values its evaluation
// gives.
auto InstanceAgain(
    const WalkFrame& frame, hir::InterfaceInstanceAccessExpr access)
    -> hir::InterfaceInstanceAccessExpr {
  const auto again = [&](hir::ExprId source) {
    const hir::Expr& evaluated = frame.Exprs().Get(source);
    return frame.Exprs().Add(
        hir::Expr{
            .type = evaluated.type,
            .data =
                hir::PrimaryExpr{.data = hir::OpaqueValueRef{.source = source}},
            .span = evaluated.span});
  };
  access.handle = again(access.handle);
  for (hir::PublishedStep& step : access.steps) {
    if (auto* loop = std::get_if<hir::PublishedGenerateLoopRef>(&step.names)) {
      loop->position = again(loop->position);
    }
  }
  return access;
}

// The call computing `held`, handed the members it reads of the instance the
// call is made on, which the call evaluates once.
auto HeldComputedNameExpr(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    HeldComputedName held, source::SpanId span) -> hir::Expr {
  const hir::ViewComputedValue& computed =
      unit_lowerer.Unit()
          .scope_classes.Signature(held.scope_class)
          .ViewComputed(held.name);
  std::vector<hir::ExprId> members;
  members.reserve(computed.reads.size());
  for (const hir::PublishedMemberId member : computed.reads) {
    members.push_back(frame.Exprs().Add(HeldMemberExpr(
        HeldMemberOf(
            unit_lowerer, InstanceAgain(frame, held.instance), held.scope_class,
            member),
        span)));
  }
  return MakeViewValueCall(
      unit_lowerer, std::move(held.instance), held.scope_class, held.name,
      members, span);
}

// The interface `held` reaches, as a value a virtual interface of its type can
// hold.
auto HeldInstanceExpr(
    UnitLowerer& unit_lowerer, HeldInstance held, source::SpanId span)
    -> hir::Expr {
  return hir::Expr{
      .type = unit_lowerer.Unit().types.Intern(
          hir::Type{
              hir::VirtualInterfaceType{.scope_class = held.scope_class}}),
      .data = std::move(held.access),
      .span = span};
}

auto ReachThroughHandle(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::ExprId handle,
    const slang::ast::VirtualInterfaceType& handle_type,
    const slang::ast::Symbol& member, source::Span span)
    -> diag::Result<ReachedThroughHandle> {
  // A port identifier a modport names without an expression stands for the
  // interface item of the same name, which is what is published; one it
  // defines by an expression is the view's own name (LRM 25.5.4), published by
  // the interface declaring the view, which may lie below the one the handle
  // holds (LRM 25.9).
  const slang::ast::Symbol* item = &member;
  if (const auto* port = member.as_if<slang::ast::ModportPortSymbol>()) {
    if (port->internalSymbol == nullptr) {
      const slang::ast::Symbol& view = port->getParentScope()->asSymbol();
      auto held = DescendThroughHandle(
          unit_lowerer, frame, handle, handle_type, *view.getParentScope(),
          port->name, span);
      if (!held) return std::unexpected(std::move(held.error()));
      const hir::ScopeClassId scope_class = held->place.scope_class;
      const hir::PublishedViewNameId name =
          PublishedViewNameOf(unit_lowerer, scope_class, view.name, port->name);
      return std::visit(
          Overloaded{
              [&](const hir::ViewDefinedPlace& place) -> ReachedThroughHandle {
                return HeldMember{
                    .access =
                        hir::InterfaceMemberAccessExpr{
                            .instance = std::move(held->instance),
                            .scope_class = scope_class,
                            .component = name},
                    .type = place.type};
              },
              [&](const hir::ViewComputedValue&) -> ReachedThroughHandle {
                return HeldComputedName{
                    .instance = std::move(held->instance),
                    .scope_class = scope_class,
                    .name = name};
              }},
          unit_lowerer.Unit()
              .scope_classes.Signature(scope_class)
              .ViewName(name));
    }
    item = port->internalSymbol;
  }

  // A name that is itself an interface the instance instantiates stands for
  // that instance, and the descent to it ends by stepping onto it.
  const auto* instance = item->as_if<slang::ast::InstanceSymbol>();
  auto descent = DescendThroughHandle(
      unit_lowerer, frame, handle, handle_type,
      instance != nullptr ? instance->body : *item->getParentScope(),
      item->name, span);
  if (!descent) return std::unexpected(std::move(descent.error()));
  if (instance != nullptr) {
    return HeldInstance{
        .access = std::move(descent->instance),
        .scope_class = unit_lowerer.InterfaceClassOf(*instance)};
  }

  const hir::ScopeClassId scope_class = descent->place.scope_class;
  const hir::ScopeClassSignature& scope =
      unit_lowerer.Unit().scope_classes.Signature(scope_class);
  const auto published = scope.FindMember(
      item->name, support::Extended(scope.class_path, descent->place.within));
  if (!published.has_value()) {
    return NotReachedFromHere(frame.InternSpan(span), item->name);
  }
  return HeldMemberOf(
      unit_lowerer, std::move(descent->instance), scope_class, *published);
}

}  // namespace

auto DescendThroughHandle(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::ExprId handle,
    const slang::ast::VirtualInterfaceType& handle_type,
    const slang::ast::Scope& scope, std::string_view name, source::Span span)
    -> diag::Result<HeldDescent> {
  // Every scope between the instance the handle holds and `scope` -- an
  // interface it instantiates, a generate block, a named block or subroutine --
  // is one that instance's interface published (LRM 23.6), stepped through the
  // way a hierarchical name steps through the scope classes it reaches.
  const hir::ScopeClassId held =
      unit_lowerer.ScopeClassOfInstance(handle_type.iface);
  // The front end resolves a name reached through a virtual interface to the
  // member it lands on and keeps no select it was written with, so a loop's
  // block on the way is selected by the value its index stood at.
  const LoopSelectOf select_of =
      [&](const slang::ast::GenerateBlockSymbol& block) -> hir::ExprId {
    return frame.Exprs().Add(
        hir::MakeIntLiteral(
            LoopIndexOf(block), unit_lowerer.Unit().builtins.int_type,
            frame.InternSpan(span)));
  };
  std::optional<PublishedDescent> descended = unit_lowerer.DescendPublished(
      held, handle_type.iface.body, scope, select_of);
  if (!descended.has_value()) {
    return NotReachedFromHere(frame.InternSpan(span), name);
  }
  // A descent to a scope selects one object at every step, since a scope is
  // inside one of them.
  auto* place = std::get_if<InPublishedScope>(&descended->place);
  if (place == nullptr) {
    throw InternalError(
        "DescendThroughHandle: a descent to a scope stands on one object");
  }
  return HeldDescent{
      .instance =
          {.handle = handle,
           .scope_class = held,
           .steps = std::move(descended->steps)},
      .place = std::move(*place)};
}

auto LowerVirtualInterfaceMember(
    UnitLowerer& unit_lowerer, WalkFrame frame, hir::ExprId handle,
    const slang::ast::VirtualInterfaceType& handle_type,
    const slang::ast::Symbol& member, const slang::ast::Type& member_type,
    source::Span span) -> diag::Result<hir::Expr> {
  // The type of a virtual interface includes the parameters of its interface
  // (LRM 25.9), which fix every constant of the instance it can hold, so a
  // constant is read off that type -- one this body states, whether or not any
  // instance of the design has those parameters -- as the width of any type
  // the body states is. The handle is still opened, since reaching a component
  // through one holding null is a fatal error.
  const auto name_through_held_instance =
      [&](diag::Result<hir::Expr> constant) -> diag::Result<hir::Expr> {
    if (!constant) return std::unexpected(std::move(constant.error()));
    const hir::ScopeClassId held =
        unit_lowerer.ScopeClassOfInstance(handle_type.iface);
    const hir::ExprId instance = frame.Exprs().Add(HeldInstanceExpr(
        unit_lowerer,
        HeldInstance{
            .access = {.handle = handle, .scope_class = held, .steps = {}},
            .scope_class = held},
        frame.InternSpan(span)));
    const hir::TypeId type = constant->type;
    return hir::MakeStaticMemberAccessExpr(
        instance, frame.Exprs().Add(*std::move(constant)), type,
        frame.InternSpan(span));
  };
  // What is reached is what the name resolves to where it is read, which for
  // an input of a clocking block read for its sampled value is the signal it
  // samples.
  const slang::ast::Symbol* named = &member;
  if (const auto* value = member.as_if<slang::ast::ValueSymbol>()) {
    auto resolved = ResolveReferent(*value, frame, frame.InternSpan(span));
    if (!resolved) return std::unexpected(std::move(resolved.error()));
    switch (resolved->kind) {
      case Referent::kParameterConstant: {
        if (member_type.isUnbounded()) {
          return MakeUnevaluatedUnboundedExpr(unit_lowerer, frame, span);
        }
        const auto& param = resolved->symbol->as<slang::ast::ParameterSymbol>();
        auto type_id = unit_lowerer.InternType(member_type, span);
        if (!type_id) return std::unexpected(std::move(type_id.error()));
        return name_through_held_instance(MakeConstantValueExpr(
            frame, param.getValue(), param.getType(), *type_id, span));
      }
      case Referent::kEnumConstant:
        return name_through_held_instance(MakeEnumConstantExpr(
            unit_lowerer, frame, *resolved->symbol, member_type, span));
      case Referent::kVariableStorage:
      case Referent::kNetStorage:
      case Referent::kClassProperty:
      case Referent::kThisHandle:
      case Referent::kPatternBinding:
      case Referent::kViewDefinedName:
      case Referent::kPrimitivePort:
      case Referent::kClockingOutput:
      case Referent::kAssertionLocal:
      case Referent::kStructureMember:
      case Referent::kNotAValue:
        break;
    }
    named = resolved->symbol;
  }
  auto reached = ReachThroughHandle(
      unit_lowerer, frame, handle, handle_type, *named, span);
  if (!reached) return std::unexpected(std::move(reached.error()));
  return std::visit(
      Overloaded{
          [&](HeldInstance& held) {
            return HeldInstanceExpr(
                unit_lowerer, std::move(held), frame.InternSpan(span));
          },
          [&](HeldMember& held) {
            return HeldMemberExpr(std::move(held), frame.InternSpan(span));
          },
          [&](HeldComputedName& held) {
            return HeldComputedNameExpr(
                unit_lowerer, frame, std::move(held), frame.InternSpan(span));
          }},
      *reached);
}

}  // namespace lyra::lowering::ast_to_hir
