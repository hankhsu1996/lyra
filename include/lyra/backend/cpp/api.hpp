#pragma once

#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/backend/cpp/artifact.hpp"
#include "lyra/backend/cpp/type_operation_bodies.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/static_data_id.hpp"
#include "lyra/source/source_manager.hpp"

namespace lyra::backend::cpp {

// The files one unit becomes: the headers other units include, the `.cpp`
// defining everything of the unit's own, and code every unit naming a
// container type writes alike -- the definitions of its class's members --
// which the project keeps one of and compiles once. A unit compiles against
// other units' headers only, never their `.cpp`. The headers are several files
// -- one per class other units may name -- so that two units can include each
// other's headers without a cycle. The `.cpp` only declares each static datum
// the code names, which the body's data file defines.
struct CppUnitArtifacts {
  std::vector<CppArtifact> declarations;
  CppArtifact code;
  std::vector<CppArtifact> shared_code;
};

// The files one unit becomes; the design root is emitted like any other unit.
// `bodies` are those built for the operations of the run-time-sized containers
// the unit names: each class's members, and the free functions the unit's code
// calls. Given `lines`, the text marks the source line each statement and
// definition was lowered from, naming each file whole, since the host compiler
// runs elsewhere, and a file is compiled only once its final text has the
// `#line` directives those marks call for. A construct this target has no form
// for is reported into `refusals` and the rest of the unit is written anyway,
// so one run reports every such construct; files from a unit that reported one
// are not a program and are not written.
auto EmitCppUnit(
    const mir::CompilationUnit& unit, const TypeOperationBodies& bodies,
    const std::optional<source::LineTables>& lines,
    diag::DiagnosticSink& refusals) -> CppUnitArtifacts;

// `text`, the final text of the emitted file `file`, with its marks of source
// lines turned into the `#line` directives each line needs to be read at the
// line marked last before it, and each line after a definition read at its own
// line of `file`, the name the project's own build compiles it by. A line's
// number is known only once the file's text is final -- a file is laid out of
// texts written apart, and a formatter moves lines -- so this runs then, as a
// parser generator counts its output's lines in the pass writing them.
auto ResolveLineDirectives(std::string_view file, std::string_view text)
    -> std::string;

// `main.cpp`, which makes the design root and runs it, handing the runtime the
// `notices` of what the program holds. It needs no other unit: a symbol only C
// code calls (LRM 35.7) is defined by the unit declaring it, which the program
// already links.
auto EmitCppHostMain(const mir::CompilationUnit& root, std::string_view notices)
    -> CppArtifact;

// `Body.data.cpp`: each static datum `unit`'s code names, at the value
// `values` holds for it, defined in the body's namespace under the name the
// code declares it by. The code is written first, since the bodies built while
// writing it may count more.
auto EmitCppStaticData(
    const mir::CompilationUnit& unit,
    const base::Translation<mir::StaticDataId, mir::ConstantValue>& values)
    -> CppArtifact;

}  // namespace lyra::backend::cpp
