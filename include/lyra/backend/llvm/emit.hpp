#pragma once

#include <memory>
#include <optional>
#include <string>
#include <string_view>

#include <llvm/Passes/OptimizationLevel.h>

#include "lyra/diag/sink.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/support/sanitizer.hpp"

namespace llvm {
class LLVMContext;
class Module;
}  // namespace llvm

namespace lyra::lir {
struct CompilationUnit;
}  // namespace lyra::lir

namespace lyra::backend::llvm_backend {

// The backend's product: a self-contained LLVM module and the context it lives
// in, kept together because the module references the context. Textual IR is a
// projection (`Print`) for inspection, not the product; the module itself is
// what downstream executes.
class EmittedModule {
 public:
  EmittedModule(
      std::unique_ptr<llvm::LLVMContext> context,
      std::unique_ptr<llvm::Module> module);
  EmittedModule(EmittedModule&&) noexcept;
  auto operator=(EmittedModule&&) noexcept -> EmittedModule&;
  EmittedModule(const EmittedModule&) = delete;
  auto operator=(const EmittedModule&) -> EmittedModule& = delete;
  ~EmittedModule();

  // The context and module together, ownership transferred out. A consumer that
  // hands the module to an execution engine takes both, since the module
  // references the context and the two must share a lifetime.
  struct Owned {
    std::unique_ptr<llvm::LLVMContext> context;
    std::unique_ptr<llvm::Module> module;
  };

  [[nodiscard]] auto Print() const -> std::string;
  // What a composer checks the module against before taking it: the symbols
  // it leaves for something else to define, and the shapes it calls them at.
  [[nodiscard]] auto Module() const -> const llvm::Module&;
  [[nodiscard]] auto Release() && -> Owned;

 private:
  std::unique_ptr<llvm::LLVMContext> context_;
  std::unique_ptr<llvm::Module> module_;
};

// Lowers one compiled unit to an LLVM module. Given `lines`, it states the
// source line each instruction was lowered from, as clang states it under
// `-gline-tables-only`. Every value type is an opaque runtime handle reached
// through the runtime facade; a callable whose result is a coroutine is a
// process step body, and a coroutine value is an opaque handle the runtime
// builds from a step entry and its environment. What the module states for the
// optimizer and the sanitizer alone follows the `level` and the `sanitizer` it
// is compiled with. A type this backend realizes no form of is refused into
// `sink`, by the name of its kind, and then nothing comes back.
auto EmitModule(
    const lir::CompilationUnit& unit,
    const std::optional<source::LineTables>& lines,
    llvm::OptimizationLevel level, support::Sanitizer sanitizer,
    diag::DiagnosticSink& sink) -> std::optional<EmittedModule>;

// The symbol a program starts at, which the host platform names rather than
// this backend.
inline constexpr std::string_view kProgramEntrySymbol = "main";

// The module holding where the program starts. A design has one, derived from
// its root unit, and it is the one thing composing a program adds to the units'
// own modules: it hands the arguments the program was started with to the
// runtime, together with the entry the root's own unit builds its object
// through and the `notices` of what the program holds. A linker starts the
// program there and a session calls it, so the two bring a design up the same
// way.
auto EmitProgramEntry(
    const lir::CompilationUnit& design_root, std::string_view notices)
    -> EmittedModule;

}  // namespace lyra::backend::llvm_backend
