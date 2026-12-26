#pragma once

#include <cstddef>
#include <filesystem>
#include <functional>
#include <optional>
#include <span>
#include <string_view>
#include <vector>

#include <llvm/Passes/OptimizationLevel.h>

#include "lyra/diag/diagnostic.hpp"

namespace lyra::backend::llvm_backend {

// What a program is made of, as a link that optimizes it whole reads it.
struct LinkTimeInputs {
  // The design's modules, as ThinLTO pre-link bitcode. Every one is part of
  // the program.
  std::span<const std::filesystem::path> modules;
  // The runtime library: an archive whose members carry their bitcode beside
  // their machine code, or machine code alone, which the host link takes as it
  // is. A member is part of the program where it defines a
  // symbol the program needs, as a linker takes an archive member.
  std::filesystem::path runtime_library;
  // Files the host link takes as machine code -- objects, archives and shared
  // libraries. Whatever they name stays defined, since no optimization here
  // can see them use it.
  std::span<const std::filesystem::path> machine_code;
};

// The objects earlier links compiled, each under the key LLVM derives from the
// module, what it imports and how it is compiled. The key does not say which
// build of the compiler that was.
struct ObjectCache {
  // The object kept under a key, where one is. Asked from several threads at
  // once.
  std::function<std::optional<std::filesystem::path>(std::string_view key)>
      find;
  // Keeps the object just written at `made` under a key, taking the file, and
  // answers where the object is now.
  std::function<diag::Result<std::filesystem::path>(
      std::string_view key, const std::filesystem::path& made)>
      keep;
};

// Optimizes the bitcode a program's inputs carry as one program, as a linker
// doing ThinLTO does: one summary of the whole, then each module optimized at
// `level` with what it imports from the others and compiled to machine code,
// `width` of them at once. Answers the objects, which the host link takes in
// place of every input that carried bitcode: one `cache` holds where it holds
// one, so a link after an edit compiles only the modules whose code or imports
// changed, and otherwise one written into `dir`. A runtime member carrying no
// bitcode is left to the host link, which takes it from the archive as it would
// anyway.
auto OptimizeAtLink(
    const LinkTimeInputs& inputs, llvm::OptimizationLevel level,
    const std::filesystem::path& dir, std::size_t width,
    const ObjectCache& cache)
    -> diag::Result<std::vector<std::filesystem::path>>;

}  // namespace lyra::backend::llvm_backend
