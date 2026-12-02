#include "lyra/lir/counts.hpp"

#include <cstdint>
#include <vector>

#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/statistics/statistics.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lir {

auto CountsOf(const CompilationUnit& unit) -> std::vector<statistics::Count> {
  // Every member of the unit is taken apart by name, so a member added to it
  // does not compile here until it is said what kind of thing it is, or that
  // it is none.
  const auto& [name, body_name, types, classes, closures, records, library_records, functions, type_operations, type_steps, implemented_traits, static_storage, definitions, constants, root] =
      unit;

  std::uint64_t operations = 0;
  std::uint64_t operations_of_arrays = 0;
  for (const auto& [operation, function] : type_operations) {
    if (!function.has_value()) continue;
    ++operations;
    operations_of_arrays +=
        types.Get(operation.type).Is<UnpackedArrayType>() ? 1 : 0;
  }

  std::uint64_t declared = 0;
  std::uint64_t members = 0;
  for (const Class& cls : classes) {
    const auto& [defining_unit, identity, linkage, base, own, dispatch, interface_tables] =
        cls;
    // What another unit defines is declared here, and held there.
    if (defining_unit.has_value()) {
      ++declared;
      continue;
    }
    members += own.size();
  }
  std::uint64_t captures = 0;
  for (const Closure& closure : closures) {
    const auto& [held, invoke] = closure;
    captures += held.size();
  }
  std::uint64_t coroutines = 0;
  for (const Function& function : functions) {
    coroutines += types.Get(function.result_type).Is<CoroutineType>() ? 1 : 0;
  }
  std::uint64_t cannot_unwind = 0;
  for (const FunctionId id : functions.Ids()) {
    cannot_unwind += functions.Attributes(id).can_unwind ? 0 : 1;
  }

  return {
      {.kind = "classes", .held = classes.size() - declared},
      {.kind = "declared classes", .held = declared},
      {.kind = "members", .held = members},
      {.kind = "functions", .held = functions.size()},
      {.kind = "coroutines", .held = coroutines},
      {.kind = "functions that cannot unwind", .held = cannot_unwind},
      {.kind = "closures", .held = closures.size()},
      {.kind = "captures", .held = captures},
      {.kind = "records", .held = records.size()},
      {.kind = "type operations", .held = operations},
      {.kind = "type operations of arrays", .held = operations_of_arrays},
      {.kind = "type steps", .held = type_steps.size()},
      {.kind = "implemented traits", .held = implemented_traits.size()},
      {.kind = "static storage", .held = static_storage.size()},
      {.kind = "definitions", .held = definitions.size()},
      {.kind = "constants", .held = constants.size()},
      {.kind = "types", .held = types.size()},
  };
}

}  // namespace lyra::lir
