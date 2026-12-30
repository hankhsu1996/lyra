#include "lyra/mir/linkage.hpp"

#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/support/linkage.hpp"

namespace lyra::mir {

auto LinkageOf(const CompilationUnit& unit, ClassId id) -> support::Linkage {
  if (unit.GetClass(id).defining_unit.has_value()) {
    return support::Linkage::kExternal;
  }
  if (IsOneDefinitionAmongBodies(unit, id)) return support::Linkage::kShared;
  if (IsPublished(unit, id)) return support::Linkage::kExternal;
  return support::Linkage::kInternal;
}

auto LinkageOf(const CompilationUnit& unit, RecordId id) -> support::Linkage {
  return unit.GetRecord(id).defining_unit.has_value()
             ? support::Linkage::kExternal
             : support::Linkage::kShared;
}

auto ForeignScopeEntryLinkage() -> support::Linkage {
  return support::Linkage::kShared;
}

auto LinkageOf(const CompilationUnit& unit, const CodeSource& at)
    -> support::Linkage {
  const auto of_namespace = [](const NamespaceReach& reach) {
    return std::visit(
        Overloaded{
            [](const ReachedByLinkageName&) {
              return support::Linkage::kExternal;
            },
            [](const ReachedByName&) { return support::Linkage::kExternal; },
            [](const ReachedByBringUpEntry&) {
              return support::Linkage::kExternal;
            },
            [](const ReachedAsObjectEntry&) {
              return support::Linkage::kExternal;
            },
            [](const ReachedInAnotherUnit&) {
              return support::Linkage::kExternal;
            },
            [](const ReachedByPosition&) {
              return support::Linkage::kInternal;
            }},
        reach);
  };
  const auto of_callable = [&](CallableId callable) {
    return std::visit(
        Overloaded{
            [&](const DeclaredByClass& owner) {
              return LinkageOf(unit, owner.cls);
            },
            [&](const ConstructsClass& owner) {
              return LinkageOf(unit, owner.cls);
            },
            [&](const DeclaredByNamespace&) {
              return of_namespace(NamespaceReachOf(unit, callable));
            },
            [&](const DeclaredByRecord& owner) {
              return LinkageOf(unit, owner.record);
            },
            [](const DeclaredByClosure&) {
              return support::Linkage::kInternal;
            }},
        unit.OwnerOf(callable));
  };
  return std::visit(
      Overloaded{
          [&](const CallableTarget& s) { return of_callable(s.callable); },
          [](const TypeOperationTarget&) {
            return support::Linkage::kInternal;
          },
          [](const ForeignScopeEntrySource&) {
            return ForeignScopeEntryLinkage();
          }},
      at);
}

auto LinkageOf(const CompilationUnit& unit, const StaticDataKey& key)
    -> support::Linkage {
  return std::visit(
      Overloaded{
          [](const SourceLocation&) { return support::Linkage::kExternal; },
          [&](const CallableAccesses& of) {
            return LinkageOf(unit, CallableTarget{.callable = of.callable});
          },
          [&](const MethodAccesses& of) { return LinkageOf(unit, of.cls); },
          [&](const ClassDefinition& of) { return LinkageOf(unit, of.cls); },
          // The design root alone defines these, once for the program.
          [](const ProgramRunTimeClass&) {
            return support::Linkage::kExternal;
          },
          [](const RunTimeClassPattern&) {
            return support::Linkage::kExternal;
          },
          // Every body building the scope declaring the typedef defines it
          // alike, as each defines a record of the unit's.
          [](const TypedefTypespec&) { return support::Linkage::kShared; },
          // A namespace is not instantiated, so its unit has one body.
          [](const NamespaceDeclarations&) {
            return support::Linkage::kExternal;
          }},
      key);
}

}  // namespace lyra::mir
