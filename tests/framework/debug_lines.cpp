#include "tests/framework/debug_lines.hpp"

#include <cstdint>
#include <filesystem>
#include <gtest/gtest.h>
#include <memory>
#include <set>
#include <string>
#include <utility>
#include <vector>

#include <llvm/BinaryFormat/Dwarf.h>
#include <llvm/DebugInfo/DIContext.h>
#include <llvm/DebugInfo/DWARF/DWARFAcceleratorTable.h>
#include <llvm/DebugInfo/DWARF/DWARFContext.h>
#include <llvm/DebugInfo/DWARF/DWARFDebugInfoEntry.h>
#include <llvm/DebugInfo/DWARF/DWARFDebugLine.h>
#include <llvm/DebugInfo/DWARF/DWARFDie.h>
#include <llvm/DebugInfo/DWARF/DWARFUnit.h>
#include <llvm/Object/ObjectFile.h>
#include <llvm/Support/Error.h>

namespace lyra::test {

namespace {

// Each line the program at `path` states some code at, by the path a debugger
// opens the line's file at.
auto LinesWithCode(const std::filesystem::path& path)
    -> std::set<std::pair<std::filesystem::path, std::uint32_t>> {
  std::set<std::pair<std::filesystem::path, std::uint32_t>> lines;
  auto binary = llvm::object::ObjectFile::createObjectFile(path.string());
  if (!binary) {
    ADD_FAILURE() << path << ": " << llvm::toString(binary.takeError());
    return lines;
  }
  const std::unique_ptr<llvm::DWARFContext> context =
      llvm::DWARFContext::create(*binary->getBinary());
  for (const std::unique_ptr<llvm::DWARFUnit>& unit :
       context->compile_units()) {
    const llvm::DWARFDebugLine::LineTable* table =
        context->getLineTableForUnit(unit.get());
    if (table == nullptr) continue;
    const auto add = [&](std::uint64_t file_index, std::uint32_t line) {
      std::string name;
      if (line == 0 ||
          !table->getFileNameByIndex(
              file_index, unit->getCompilationDir(),
              llvm::DILineInfoSpecifier::FileLineInfoKind::AbsoluteFilePath,
              name)) {
        return;
      }
      lines.emplace(std::filesystem::path(name).lexically_normal(), line);
    };
    for (const llvm::DWARFDebugLine::Row& row : table->Rows) {
      if (row.IsStmt != 0) add(row.File, row.Line);
    }
    for (const llvm::DWARFDebugInfoEntry& entry : unit->dies()) {
      const llvm::DWARFDie die(unit.get(), &entry);
      if (die.getTag() != llvm::dwarf::DW_TAG_inlined_subroutine) continue;
      std::uint32_t file = 0;
      std::uint32_t line = 0;
      std::uint32_t column = 0;
      std::uint32_t discriminator = 0;
      die.getCallerFrame(file, line, column, discriminator);
      add(file, line);
    }
  }
  return lines;
}

}  // namespace

auto SourceLinesWithCode(const std::filesystem::path& path)
    -> std::set<std::pair<std::string, std::uint32_t>> {
  std::set<std::pair<std::string, std::uint32_t>> lines;
  for (const auto& [file, line] : LinesWithCode(path)) {
    if (file.extension() == ".sv" || file.extension() == ".svh") {
      lines.emplace(file.filename().string(), line);
    }
  }
  return lines;
}

auto SourcePathsWithCode(
    const std::filesystem::path& path, const std::filesystem::path& dir)
    -> std::set<std::filesystem::path> {
  std::set<std::filesystem::path> files;
  for (const auto& [file, line] : LinesWithCode(path)) {
    if (file.string().starts_with((dir / "").string()) &&
        std::filesystem::is_regular_file(file)) {
      files.insert(file);
    }
  }
  return files;
}

auto NameIndexesCoveringPart(const std::filesystem::path& path)
    -> std::vector<std::uint32_t> {
  std::vector<std::uint32_t> partial;
  auto binary = llvm::object::ObjectFile::createObjectFile(path.string());
  if (!binary) {
    ADD_FAILURE() << path << ": " << llvm::toString(binary.takeError());
    return partial;
  }
  const std::unique_ptr<llvm::DWARFContext> context =
      llvm::DWARFContext::create(*binary->getBinary());
  const auto units = static_cast<std::uint32_t>(context->getNumCompileUnits());
  for (const llvm::DWARFDebugNames::NameIndex& index :
       context->getDebugNames()) {
    if (index.getCUCount() != units) partial.push_back(index.getCUCount());
  }
  return partial;
}

}  // namespace lyra::test
