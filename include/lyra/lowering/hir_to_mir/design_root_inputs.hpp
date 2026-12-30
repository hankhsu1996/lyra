#pragma once

#include <functional>
#include <map>
#include <string>
#include <vector>

#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/lowering/hir_to_mir/design_namespaces.hpp"

namespace lyra::lowering::hir_to_mir {

// The object entry of a unit the design root's tables name, as that unit
// published it: the type of each value the entry takes after where the object
// hangs, its segment and its construction table, in the design root's own
// types.
struct PublishedObjectEntry {
  std::vector<hir::TypeId> handed;
};

// What the design root is lowered with beside its own scope, and no source
// unit is: every namespace the root brings up, what the program states of the
// run-time classes of every specialization, which the root defines, what every
// lowering of the design builds, from which the root states every construction
// table, the root's own lowering among them, how the root numbers the text
// supplied to each, and the object entry of every unit those tables make, by
// the unit's name.
struct DesignRootInputs {
  DesignNamespaces namespaces;
  hir::StatedRunTimeClasses run_time_classes;
  DesignInstantiations instantiations;
  SuppliedPieces supplied;
  hir::LoweringRef root;
  std::map<std::string, PublishedObjectEntry, std::less<>> object_entries;
};

}  // namespace lyra::lowering::hir_to_mir
