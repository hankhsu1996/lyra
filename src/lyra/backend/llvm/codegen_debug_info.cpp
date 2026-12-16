#include "lyra/backend/llvm/codegen_debug_info.hpp"

#include <format>
#include <optional>
#include <string_view>

#include <llvm/BinaryFormat/Dwarf.h>
#include <llvm/IR/DIBuilder.h>
#include <llvm/IR/DebugInfoMetadata.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Metadata.h>
#include <llvm/IR/Module.h>

#include "lyra/base/version.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::backend::llvm_backend {

CodeGenDebugInfo::CodeGenDebugInfo(
    llvm::Module& module, std::string_view body_name,
    const source::LineTables& lines)
    : builder_(module),
      positions_(lines.positions),
      compilation_directory_(lines.compilation_directory.string()),
      // DWARF has no code for SystemVerilog, so the unit says C++, as clang
      // says of the C++ the other backend writes for the same unit. It writes
      // no index of names, as clang writes none unless asked for one: a
      // debugger takes an index as the whole program's, and one per unit
      // linked side by side is an index it drops.
      compile_unit_(builder_.createCompileUnit(
          llvm::dwarf::DW_LANG_C_plus_plus_14, FileNamed(body_name),
          std::format("lyra {}", base::LyraVersion()), false, "", 0, "",
          llvm::DICompileUnit::LineTablesOnly, 0, true, false,
          llvm::DICompileUnit::DebugNameTableKind::None)) {
  module.addModuleFlag(llvm::Module::Max, "Dwarf Version", 5);
  module.addModuleFlag(
      llvm::Module::Warning, "Debug Info Version",
      llvm::DEBUG_METADATA_VERSION);
}

auto CodeGenDebugInfo::FileNamed(std::string_view name) -> llvm::DIFile* {
  return builder_.createFile(name, compilation_directory_);
}

void CodeGenDebugInfo::EmitFunctionStart(
    llvm::Function& function, std::string_view name, source::SpanId span) {
  const std::optional<source::PresumedLoc> declared =
      positions_->PresumedLocOf(span);
  const llvm::DISubprogram::DISPFlags flags =
      llvm::DISubprogram::SPFlagDefinition;
  // A subprogram's type says nothing in a line table, but every subprogram has
  // one, so it is the type taking and answering nothing, as clang's is.
  llvm::DISubroutineType* const type =
      builder_.createSubroutineType(builder_.getOrCreateTypeArray({}));
  llvm::DISubprogram* const subprogram =
      declared.has_value()
          ? builder_.createFunction(
                compile_unit_, name, "", FileNamed(declared->file),
                declared->line, type, declared->line, llvm::DINode::FlagZero,
                flags)
          : builder_.createFunction(
                compile_unit_, name, "", compile_unit_->getFile(), 0, type, 0,
                llvm::DINode::FlagArtificial, flags);
  function.setSubprogram(subprogram);
}

void CodeGenDebugInfo::EmitLocation(
    llvm::IRBuilderBase& builder, const llvm::Function& function,
    source::SpanId span) {
  llvm::DISubprogram* const subprogram = function.getSubprogram();
  const std::optional<source::PresumedLoc> at = positions_->PresumedLocOf(span);
  if (!at.has_value()) {
    builder.SetCurrentDebugLocation(
        llvm::DILocation::get(subprogram->getContext(), 0, 0, subprogram));
    return;
  }
  // A line in another file than the function's -- text an `include brought
  // in, or a line directive moved -- is scoped to that file within the
  // function, as clang scopes one.
  llvm::DIFile* const file = FileNamed(at->file);
  llvm::DIScope* const scope =
      file == subprogram->getFile()
          ? static_cast<llvm::DIScope*>(subprogram)
          : builder_.createLexicalBlockFile(subprogram, file);
  builder.SetCurrentDebugLocation(
      llvm::DILocation::get(
          subprogram->getContext(), at->line, at->column, scope));
}

void CodeGenDebugInfo::Finalize() {
  builder_.finalize();
}

}  // namespace lyra::backend::llvm_backend
