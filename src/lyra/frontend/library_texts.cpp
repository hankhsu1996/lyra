#include "lyra/frontend/library_texts.hpp"

#include <array>
#include <span>
#include <string>
#include <string_view>

#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/syntax/SyntaxTree.h>
#include <slang/text/SourceLocation.h>
#include <slang/text/SourceManager.h>

#include "lyra/base/internal_error.hpp"

namespace lyra::frontend {

namespace {

// The tree a unit was created from takes all of its sources before it reads
// any of them, the last one first, and takes a file one of them includes only
// at the directive, so the first buffer it took is one of its sources, never a
// header. Every unit of a design is created from a tree that took at least one.
auto BufferOf(const slang::ast::CompilationUnitSymbol& unit)
    -> slang::BufferID {
  if (unit.syntaxTree == nullptr) {
    throw InternalError("BufferOf: compilation unit was read from no tree");
  }
  const std::span<const slang::BufferID> buffers =
      unit.syntaxTree->getSourceBufferIds();
  if (buffers.empty()) {
    throw InternalError("BufferOf: compilation unit was read from no source");
  }
  return buffers.front();
}

}  // namespace

auto SourceFileNameOf(const slang::ast::CompilationUnitSymbol& unit)
    -> std::string {
  const slang::BufferID buffer = BufferOf(unit);
  return unit.syntaxTree->sourceManager().getPathForFileMacro(
      slang::SourceLocation(buffer, 0));
}

auto LibraryTextOf(const slang::ast::CompilationUnitSymbol& unit)
    -> const LibraryText* {
  const slang::BufferID buffer = BufferOf(unit);
  const std::string_view name =
      unit.syntaxTree->sourceManager().getRawFileName(buffer);
  static constexpr std::array kTexts = {&kStdDefinitions, &kCoverageLibrary};
  for (const LibraryText* text : kTexts) {
    if (text->buffer == name) {
      return text;
    }
  }
  return nullptr;
}

}  // namespace lyra::frontend
