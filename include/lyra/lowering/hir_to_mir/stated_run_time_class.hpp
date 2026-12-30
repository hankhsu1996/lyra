#pragma once

#include <functional>

#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/compilation_unit.hpp"

namespace lyra::lowering::hir_to_mir {

// States each of `stated`, everything the design's specializations state of
// their run-time classes, as a static datum of `unit`: one of no instance
// whole, with a variable of the unit's own holding its static properties, null
// until it is prepared, and those of instances as the pattern the run makes
// each from. `unit` is the one composing the design, so one specialization more
// compiles no code again. `lowerings` says which body the code of each
// specialization is, and `class_of` is the class of `unit` each class is
// declared as there.
void DefineRunTimeClasses(
    mir::CompilationUnit& unit, const hir::StatedRunTimeClasses& stated,
    const DesignInstantiations& lowerings,
    const std::function<mir::ClassId(const hir::ClassKey&)>& class_of);

}  // namespace lyra::lowering::hir_to_mir
