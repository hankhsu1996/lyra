#pragma once

#include <cstddef>

namespace slang::ast {
class CallExpression;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Whether making `call` evaluates its argument at `position`, so that what the
// argument reads and changes is read and changed by the call. Every argument
// is, but one the front end binds for its type alone, such as the operand of
// an LRM 20.6 / 20.7 query. Such an operand is evaluated all the same where
// the answer is read from its value, as a dynamically sized value's extent is.
[[nodiscard]] auto EvaluatesArgument(
    const slang::ast::CallExpression& call, std::size_t position) -> bool;

}  // namespace lyra::lowering::ast_to_hir
