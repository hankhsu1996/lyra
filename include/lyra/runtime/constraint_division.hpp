#pragma once

#include <cstddef>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/randomize_work.hpp"

namespace lyra::runtime {

// `text`, the first `conditions` of whose roots hold wherever the others are
// asked about, with every division by what is then a power of two or zero
// stated as the bits of the dividend it takes, as LLVM states one whose divisor
// it proves to be a power of two (InstCombine's visitURem and visitUDiv). The
// roots stay in their places and mean the same.
//
// Which values a term reads may change, so this is for a question about to be
// answered, and never for the text of a constraint.
[[nodiscard]] auto DivisionsSimplified(
    const NumberedTerms& text, std::size_t conditions, RandomizeWork& work)
    -> NumberedTerms;

}  // namespace lyra::runtime
