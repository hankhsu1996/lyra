#pragma once

#include <string>
#include <string_view>

#include <llvm/IR/DIBuilder.h>

#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"

namespace llvm {
class DICompileUnit;
class DIFile;
class Function;
class IRBuilderBase;
class Module;
}  // namespace llvm

namespace lyra::backend::llvm_backend {

// What a module states for a debugger, as clang's `CGDebugInfo` states it under
// `-gline-tables-only`: one compile unit, a subprogram for each function the
// unit defines, and the line of each instruction. A module made with no line
// tables has none of this, and its code generation asks nothing of it.
class CodeGenDebugInfo {
 public:
  // The compile unit is named for the body the module holds, as rustc names
  // each codegen unit's: an object's compile unit needs a name no other object
  // of the program has, and the lines name their own files whatever it is.
  CodeGenDebugInfo(
      llvm::Module& module, std::string_view body_name,
      const source::LineTables& lines);

  // Describes `function`, the body of a function declared at `span`, and
  // attaches that description to it; one declared at no piece of source is
  // artificial, at line 0, as a function the compiler made is.
  void EmitFunctionStart(
      llvm::Function& function, std::string_view name, source::SpanId span);

  // Makes what `builder` inserts next into `function`, described already,
  // stand at `span`; where `span` is no piece of source, at line 0 of the
  // function, as clang's `CreateDefaultArtificial` does.
  void EmitLocation(
      llvm::IRBuilderBase& builder, const llvm::Function& function,
      source::SpanId span);

  // Completes the descriptions, which the module carries from then on.
  void Finalize();

 private:
  auto FileNamed(std::string_view name) -> llvm::DIFile*;

  llvm::DIBuilder builder_;
  const source::PresumedLocs* positions_;
  std::string compilation_directory_;
  llvm::DICompileUnit* compile_unit_;
};

}  // namespace lyra::backend::llvm_backend
