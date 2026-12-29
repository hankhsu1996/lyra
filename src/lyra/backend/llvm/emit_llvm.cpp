#include <atomic>
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/CFG.h>
#include <llvm/IR/Constant.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
#include <llvm/Passes/OptimizationLevel.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/raw_ostream.h>

#include "lyra/backend/llvm/codegen_module.hpp"
#include "lyra/backend/llvm/emit.hpp"
#include "lyra/backend/llvm/runtime_entry.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/symbol_name.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::backend::llvm_backend {

namespace {

// How many modules a build made.
constexpr base::WorkCounter kModules{"modules"};

// How many branches of the code handed to the optimizer go back, to the block
// they leave or one standing before it. A pass going over a function in the
// order its blocks stand meets what such a branch leads to before it has
// settled the branch, so it goes over the function again: a loop has one, and
// code that has many without looping costs the optimizer more than its length.
constexpr base::WorkCounter kBackwardBranches{"backward branches"};

auto CountBackwardBranches(const llvm::Module& module) -> std::uint64_t {
  std::uint64_t backward = 0;
  for (const llvm::Function& function : module) {
    llvm::SmallPtrSet<const llvm::BasicBlock*, 32> standing_so_far;
    for (const llvm::BasicBlock& block : function) {
      standing_so_far.insert(&block);
      for (const llvm::BasicBlock* const next : llvm::successors(&block)) {
        backward += standing_so_far.contains(next) ? 1 : 0;
      }
    }
  }
  return backward;
}

}  // namespace

EmittedModule::EmittedModule(
    std::unique_ptr<llvm::LLVMContext> context,
    std::unique_ptr<llvm::Module> module)
    : context_(std::move(context)), module_(std::move(module)) {
  kModules.Add(1);
}

EmittedModule::EmittedModule(EmittedModule&&) noexcept = default;
auto EmittedModule::operator=(EmittedModule&&) noexcept
    -> EmittedModule& = default;
EmittedModule::~EmittedModule() = default;

auto EmittedModule::Print() const -> std::string {
  std::string out;
  llvm::raw_string_ostream os(out);
  module_->print(os, nullptr);
  return os.str();
}

auto EmittedModule::Module() const -> const llvm::Module& {
  return *module_;
}

auto EmittedModule::Release() && -> Owned {
  return Owned{.context = std::move(context_), .module = std::move(module_)};
}

auto EmitModule(
    const lir::CompilationUnit& unit,
    const std::optional<source::LineTables>& lines,
    llvm::OptimizationLevel level, support::Sanitizer sanitizer,
    diag::DiagnosticSink& sink) -> std::optional<EmittedModule> {
  std::optional<EmittedModule> emitted =
      CodeGenModule(unit, lines, level, sanitizer).Run(sink);
  if (emitted.has_value() &&
      base::CountingWork().load(std::memory_order_relaxed)) {
    kBackwardBranches.Add(CountBackwardBranches(emitted->Module()));
  }
  return emitted;
}

auto EmitProgramEntry(
    const lir::CompilationUnit& design_root, std::string_view notices)
    -> EmittedModule {
  if (!design_root.root.has_value()) {
    throw InternalError("llvm codegen: the design root roots no object tree");
  }
  auto context = std::make_unique<llvm::LLVMContext>();
  auto module = std::make_unique<llvm::Module>(kProgramEntrySymbol, *context);
  llvm::PointerType* const ptr_ty = llvm::PointerType::getUnqual(*context);
  llvm::IntegerType* const int_ty = llvm::Type::getInt32Ty(*context);

  // The root is built through the entry its own unit builds its object
  // through, as an instance of another unit is.
  auto* const make_root = llvm::cast<llvm::Constant>(
      module
          ->getOrInsertFunction(
              lir::ObjectEntrySymbol(
                  design_root.name, design_root.body_name, std::nullopt),
              llvm::FunctionType::get(ptr_ty, {ptr_ty, ptr_ty}, false))
          .getCallee());
  auto* const entry = llvm::Function::Create(
      llvm::FunctionType::get(int_ty, {int_ty, ptr_ty}, false),
      llvm::Function::ExternalLinkage, kProgramEntrySymbol, module.get());
  llvm::IRBuilder<> builder(llvm::BasicBlock::Create(*context, "", entry));
  // The program's notices, which it prints when asked.
  llvm::Constant* const program_notices =
      builder.CreateGlobalString(notices, "lyra.notices");
  const llvm::FunctionCallee run = module->getOrInsertFunction(
      RuntimeSymbol(RuntimeOp::kRunProgram),
      llvm::FunctionType::get(int_ty, {int_ty, ptr_ty, ptr_ty, ptr_ty}, false));
  builder.CreateRet(builder.CreateCall(
      run, {entry->getArg(0), entry->getArg(1), make_root, program_notices}));
  return EmittedModule{std::move(context), std::move(module)};
}

}  // namespace lyra::backend::llvm_backend
