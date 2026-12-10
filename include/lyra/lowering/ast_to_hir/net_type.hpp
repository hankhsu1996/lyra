#pragma once

#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/NetType.h>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/support/data_object.hpp"

namespace lyra::lowering::ast_to_hir {

// The net type a declaration carries (LRM 6.6). The source spelling is kept as
// declared, so `wire` and `tri` stay distinct here even though they are one net
// type. A net type the compiler does not model is refused by name.
auto TranslateNetType(
    const slang::ast::NetType& net_type, diag::SourceSpan span)
    -> diag::Result<support::NetType>;

// What the declaration of `net` states of how it resolves: its net type, the
// charge a `trireg` stores at (LRM 6.6.4), and whether its net type resolves
// its drivers (LRM 6.7.1). Its declaring unit builds the net from it and
// publishes it, and a connection to the net compares it.
auto NetDeclOf(const slang::ast::NetSymbol& net, diag::SourceSpan span)
    -> diag::Result<hir::StructuralNetDecl>;

}  // namespace lyra::lowering::ast_to_hir
