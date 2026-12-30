#include "lyra/mir/dispatch_table.hpp"

#include <algorithm>
#include <cstdint>
#include <iterator>
#include <map>
#include <optional>
#include <span>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/support/library_callback.hpp"

namespace lyra::mir {

namespace {

// The behavior `callable`, taking the part `role` in dispatch, gives a body for
// or leaves abstract.
auto BehaviorOf(CallableId callable, const VirtualDispatchRole& role)
    -> VirtualSlot {
  return std::visit(
      Overloaded{
          [&](const IntroducesVirtualSlot&) {
            return VirtualSlot{.introduced_by = callable};
          },
          [](const OverridesVirtualSlot& overriding) {
            return overriding.overridden;
          }},
      role);
}

void AppendInterface(
    const CompilationUnit& unit, ClassId iface, std::vector<ClassId>& out) {
  if (std::ranges::find(out, iface) != out.end()) {
    return;
  }
  out.push_back(iface);
  for (const ClassId extended : unit.GetClass(iface).implements) {
    AppendInterface(unit, extended, out);
  }
}

}  // namespace

auto DispatchTableOf(const CompilationUnit& unit, ClassId cls)
    -> std::vector<VirtualSlot> {
  const Class& declared = unit.GetClass(cls);
  std::vector<VirtualSlot> table;
  if (const std::optional<ClassId> base = DeclaredBase(declared)) {
    table = DispatchTableOf(unit, *base);
  }
  for (const CallableId callable : IntroducedBehaviors(unit, cls)) {
    table.push_back(VirtualSlot{.introduced_by = callable});
  }
  return table;
}

auto DispatchedBodies(const CompilationUnit& unit, ClassId cls)
    -> std::map<CallableId, std::optional<CallableId>> {
  std::map<CallableId, std::optional<CallableId>> bodies;
  for (std::optional<ClassId> at = cls; at.has_value();
       at = DeclaredBase(unit.GetClass(*at))) {
    for (const CallableId callable : unit.CallablesOf(*at).callables) {
      const std::optional<VirtualDispatchRole>& role =
          VirtualDispatchOf(unit, callable);
      if (!role.has_value()) continue;
      // A class nearer the object has already given what it gives.
      bodies.emplace(
          BehaviorOf(callable, *role).introduced_by,
          IsLeftAbstract(*role) ? std::nullopt : std::optional{callable});
    }
  }
  return bodies;
}

auto CallbackBodyOf(
    const CompilationUnit& unit, ClassId cls, support::LibraryCallback callback)
    -> std::optional<CallableId> {
  for (std::optional<ClassId> at = cls; at.has_value();
       at = DeclaredBase(unit.GetClass(*at))) {
    if (const std::optional<CallableId> body =
            unit.GetClass(*at).CallbackBody(callback)) {
      return body;
    }
  }
  return std::nullopt;
}

auto RunTimeClassFieldOf(const CompilationUnit& unit, ClassId cls)
    -> std::optional<ClassFieldTarget> {
  for (std::optional<ClassId> at = cls; at.has_value();
       at = DeclaredBase(unit.GetClass(*at))) {
    if (const std::optional<FieldId> field = unit.GetClass(*at).run_time_class;
        field.has_value()) {
      return ClassFieldTarget{.owner = *at, .slot = *field};
    }
  }
  return std::nullopt;
}

auto InterfacesOf(const CompilationUnit& unit, ClassId cls)
    -> std::vector<ClassId> {
  const Class& declared = unit.GetClass(cls);
  std::vector<ClassId> out;
  if (const std::optional<ClassId> base = DeclaredBase(declared)) {
    out = InterfacesOf(unit, *base);
  }
  for (const ClassId named : declared.implements) {
    AppendInterface(unit, named, out);
  }
  return out;
}

auto RequirementsOf(const CompilationUnit& unit, ClassId iface)
    -> std::vector<VirtualSlot> {
  std::vector<VirtualSlot> out;
  for (const CallableId callable : IntroducedBehaviors(unit, iface)) {
    out.push_back(VirtualSlot{.introduced_by = callable});
  }
  return out;
}

auto IntroducedBehaviors(const CompilationUnit& unit, ClassId cls)
    -> std::span<const CallableId> {
  return unit.CallablesOf(cls).introduced;
}

auto IntroducedPosition(
    const CompilationUnit& unit, const VirtualSlot& behavior) -> std::uint32_t {
  const std::span<const CallableId> introduced =
      IntroducedBehaviors(unit, DeclaringClassOf(unit, behavior.introduced_by));
  const auto at = std::ranges::lower_bound(introduced, behavior.introduced_by);
  if (at == introduced.end() || *at != behavior.introduced_by) {
    throw InternalError(
        "mir::IntroducedPosition: a dispatch names a callable introducing no "
        "behavior -- please report this as a bug");
  }
  return static_cast<std::uint32_t>(
      std::ranges::distance(introduced.begin(), at));
}

auto DispatchNameOf(const CompilationUnit& unit, CallableId method)
    -> DispatchName {
  const Class& cls = unit.GetClass(DeclaringClassOf(unit, method));
  const auto own_name = [&] -> DispatchName {
    const std::optional<std::string_view> name =
        NameOf(cls.named_callables, method);
    if (!name.has_value()) {
      throw InternalError(
          "mir::DispatchNameOf: a method introducing a behavior has no name -- "
          "please report this as a bug");
    }
    return *name;
  };
  // A body the library calls on an object of the class is named by what the
  // library calls it for.
  if (const std::optional<support::LibraryCallback> callback =
          cls.CallbackAnsweredBy(method)) {
    return *callback;
  }
  const std::optional<VirtualDispatchRole>& role =
      VirtualDispatchOf(unit.callables.Get(method));
  if (!role.has_value()) {
    throw InternalError(
        "mir::DispatchNameOf: a method that neither takes part in dispatch nor "
        "answers the library is named by no behavior -- please report this as "
        "a bug");
  }
  return std::visit(
      Overloaded{
          [&](const IntroducesVirtualSlot&) -> DispatchName {
            return own_name();
          },
          [&](const OverridesVirtualSlot& taken) -> DispatchName {
            return DispatchNameOf(unit, taken.overridden.introduced_by);
          }},
      *role);
}

}  // namespace lyra::mir
