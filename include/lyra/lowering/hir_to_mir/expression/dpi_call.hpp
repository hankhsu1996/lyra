#pragma once

// DPI-C call lowering (LRM 35): the SystemVerilog / C foreign-language
// boundary. An `import "DPI-C"` call converts each SV actual to the C
// representation of its formal (LRM Annex H.7), calls the import, and converts
// what the foreign side wrote back; an `export "DPI-C"` synthesizes the C entry
// point foreign code calls to reach an SV subroutine. Both sides share the
// conversions, kept here so the ordinary-call dispatch stays free of the DPI
// ABI surface.

#include <optional>
#include <span>
#include <string>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/foreign_export.hpp"
#include "lyra/hir/foreign_import.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/foreign_linkage.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/dpi_abi.hpp"

namespace lyra::lowering::hir_to_mir {

class UnitLowerer;
class ProcessLowerer;

// The signature a DPI-C declaration publishes to the C side (LRM 35.5.6): one
// binding per formal, typed as the value crosses the boundary, plus the type
// the entry point returns. It is the signature alone; a direction that defines
// the callable adds its body on top. Carrying the prototype as an ordinary
// signature is what lets an import's declaration and an export's definition
// render through one path, so the two can never disagree.
auto MakeForeignSignature(
    UnitLowerer& unit_lowerer, std::span<const hir::DpiParamAbi> params,
    support::DpiScalarAbi ret_abi, bool is_task) -> mir::CallableCode;

// Declares an import (LRM 35.4) and answers the callable every call of it
// names. Its foreign symbol is a bodyless callable publishing the prototype,
// which the unit's namespace owns because the DPI-C name space is
// program-global and contains no class; the user's C supplies the definition.
// An import that may write a file (LRM 35.5.1.3) is entered through a body the
// unit defines in front of the symbol, which first hands over what the design
// wrote, since foreign code writes the same standard output through the C
// library. It is stated once per import, as cgo enters C through one wrapper
// per C function, so no shape a call takes can leave it out. A pure import
// performs no file operation (LRM 35.5.2), and its calls name the symbol.
auto AddForeignImport(
    UnitLowerer& unit_lowerer, const hir::ForeignImportDecl& import)
    -> mir::CallableId;

// LRM 35.4 import call: a call of the import, wrapped in the conversions of
// its actuals. They are built here, at the call, because an open-array
// formal leaves a dimension unsized (LRM 35.5.6.1) and the actual's own static
// type is what fixes it -- a fact only the call site holds. A boundary that
// needs body locals of its own lowers to a statement sequence; one that needs
// none is a plain expression.
template <ExprLowerer Lowerer>
auto LowerForeignImportCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::ForeignImportRef& ref, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

// The one import call above that is not an expression: a function whose
// boundary needs body locals and whose foreign side returns nothing. Crossing
// the boundary is the whole of what it does, so it lowers to a sequence of
// statements with no value for an enclosing expression to have wanted. Returns
// nullopt for every other import call, which the expression form lowers.
auto LowerForeignImportCallStmtForm(
    ProcessLowerer& lowerer, WalkFrame frame,
    const std::optional<std::string>& label, const hir::CallExpr& c,
    const hir::ForeignImportRef& ref) -> std::optional<diag::Result<mir::Stmt>>;

// The C-ABI adaptation of one exported subroutine (LRM 35.5): the entry's own
// body, the program-global name the foreign side reaches it by, and the
// prototype that name publishes. Kept as those facts rather than a finished
// declaration because a subroutine of a scope is published as an entry the
// scope holds and a package's as a linked symbol of the package's own
// namespace, and which of the two applies is the caller's own situation rather
// than something to restate here.
struct ForeignExportEntry {
  mir::CallableCode code;
  mir::ForeignLinkage linkage;
  mir::TypeId signature;
  // What the name answers a foreign caller where the call reached nothing of
  // the design: the kind of subroutine it is, and what its result crosses as.
  hir::SubroutineKind kind = hir::SubroutineKind::kFunction;
  support::DpiScalarAbi ret_abi = support::DpiScalarAbi::kVoid;
};

// Builds that adaptation: what the C caller lent converts to the exported
// subroutine's SV arguments, the subroutine is called through the context the
// entry recovers, and the result and each written formal convert back.
// `target` is the callable the body
// calls -- a subroutine a scope's class declares dispatches on a `self`, which
// the entry takes as its own first parameter; one a package's namespace
// declares is a free function taking the run's effects -- so who declares it
// also fixes what that context is.
// `context_frame` supplies the enclosing class for a receiver (a bare frame
// otherwise); `result_type` is the exported subroutine's result type the
// writeback destructures.
auto SynthesizeForeignExportEntry(
    UnitLowerer& module, const WalkFrame& context_frame,
    mir::CallableTarget target, mir::TypeId result_type,
    const hir::ForeignExportDecl& export_decl) -> ForeignExportEntry;

// Records what `unit` states of one exported name whose entries sit on scopes
// (LRM 35.5.3): its prototype, and the program-global symbol a foreign source
// calls. Those entries are compiled once per body of the scope's unit, so
// the symbol cannot call any one of them -- it resolves the entry against the
// scope the foreign call chain established, restores it to the prototype it was
// generated with, and calls it, inside the same region an entry stands in. The
// body is a function of the name -- its prototype, and what it answers where
// the call reached nothing -- alone, which is why every unit declaring a scope
// that exports the name can define it identically and leave keeping one to
// whoever assembles the program (LRM 35.4). States nothing where the unit
// already states that name.
void PublishForeignScopeName(
    UnitLowerer& module, const ForeignExportEntry& exported);

}  // namespace lyra::lowering::hir_to_mir
