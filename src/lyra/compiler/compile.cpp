#include "lyra/compiler/compile.hpp"

#include <memory>
#include <optional>
#include <utility>

#include <slang/ast/Compilation.h>
#include <slang/diagnostics/TextDiagnosticClient.h>
#include <slang/driver/Driver.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/frontend/load.hpp"
#include "lyra/lowering/ast_to_hir/declared_design.hpp"
#include "lyra/source/source_manager.hpp"

namespace lyra::compiler {

auto RunFrontEnd(slang::driver::Driver& driver) -> FrontEndResult {
  FrontEndResult result;

  auto parse = frontend::Elaborate(driver);
  if (!parse) {
    result.diagnostics = driver.textDiagClient->getString();
    return result;
  }

  // Running AST->HIR over an AST slang rejected would bury the front end's own
  // account under follow-on errors, so an error here answers with no
  // elaboration at all.
  if (!frontend::ReportSlangDiagnostics(
          driver, *parse->compilation, result.diagnostics)) {
    return result;
  }

  result.elaborated = std::move(*parse);
  return result;
}

auto DeclareUnits(
    std::unique_ptr<slang::ast::Compilation> elaborated,
    support::LoweringPolicy policy, diag::DiagnosticSink& sink,
    const source::SourceManager& sources) -> std::optional<ElaboratedDesign> {
  // Taking the AST is what hands it to the units, so a run has exactly one of
  // these to make and nothing to fall back on if it is asked for twice.
  if (elaborated == nullptr) {
    throw InternalError(
        "DeclareUnits: the elaborated design has already been taken, so there "
        "is none left to declare");
  }
  auto units = lowering::ast_to_hir::DeclaredDesign::Declare(
      std::move(elaborated), policy, sink);
  if (!units) {
    return std::nullopt;
  }
  return ElaboratedDesign{
      .units = *std::move(units),
      .sources = &sources,
      .combinational_updates = policy.combinational_updates,
      .process_hints = policy.process_hints};
}

}  // namespace lyra::compiler
