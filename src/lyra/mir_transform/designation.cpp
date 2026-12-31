#include "lyra/mir_transform/designation.hpp"

#include <optional>
#include <variant>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::mir_transform {

namespace {

// The step the call `call` designates its part by.
auto StepOf(const mir::CallExpr& call) -> DesignationStep {
  if (const std::optional<mir::CallPart>& part =
          std::get<mir::Direct>(call.callee).part) {
    return std::visit(
        Overloaded{
            [](const base::ComponentIndex& position) -> DesignationStep {
              return mir::FieldRef{
                  mir::ComponentFieldTarget{.position = position}};
            },
            [](const mir::TagCheckedMemberTarget& member) -> DesignationStep {
              return mir::FieldRef{member};
            },
            [](const mir::ClassFieldTarget&) -> DesignationStep {
              throw InternalError(
                  "mir_transform: a write into a variable designates a "
                  "property of an object -- please report this as a bug");
            }},
        *part);
  }
  const std::optional<support::BuiltinFn> designates =
      mir::DirectBuiltinFn(call);
  if (designates == support::BuiltinFn::kDesignateElement ||
      designates == support::BuiltinFn::kDynamicArrayDesignateElement ||
      designates == support::BuiltinFn::kQueueDesignateElement) {
    return ElementStep{
        .entry = support::BuiltinFn::kElementMut,
        .coordinate = call.arguments.at(0)};
  }
  if (designates == support::BuiltinFn::kAssocDesignateElement) {
    return ElementStep{
        .entry = support::BuiltinFn::kAssocElementMut,
        .coordinate = call.arguments.at(0)};
  }
  throw InternalError(
      "mir_transform: a write designates a part by an entry reaching no "
      "element -- please report this as a bug");
}

}  // namespace

auto DesignatedByAt(const mir::Expr& expr) -> std::optional<DesignatedBy> {
  const auto* call = std::get_if<mir::CallExpr>(&expr.data);
  if (call == nullptr ||
      mir::DirectBuiltinFn(*call) == support::BuiltinFn::kDesignateWhole) {
    return std::nullopt;
  }
  return DesignatedBy{
      .taken_on = mir::ReceiverOf(*call), .step = StepOf(*call)};
}

}  // namespace lyra::mir_transform
