#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"

namespace lyra::runtime {

// The questions a call asks of its constraints, each of some conditions over
// whole values. An answer follows from the text of the question alone -- the
// conditions, numbered by themselves, and what is asked of them -- so it is the
// same whatever else the call states and whatever was asked before (LRM 18.14),
// and a question met again is answered by what was worked out then. How one is
// worked out, over the bits of its values, shows nowhere outside.

// The words of a value, the least significant first, clear above its width.
using TermValue = std::vector<std::uint64_t>;

// A value of each of `asked`, together uniform among the values they take
// together where every one of `conditions` holds (LRM 18.5.9), `node_budget`
// bounding the diagram they are counted by; none where nothing makes them hold.
[[nodiscard]] auto DrawValues(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t node_budget, DrawRng& rng)
    -> std::optional<std::vector<TermValue>>;

// How many values `asked` take together where every one of `conditions` holds;
// none where they cannot be counted within `node_budget`.
[[nodiscard]] auto CountValues(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t node_budget)
    -> std::optional<Natural>;

// Every value `asked` take together where every one of `conditions` holds, in
// an order the question alone decides; none where there are more than `limit`.
[[nodiscard]] auto ValuesUpTo(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> asked, std::size_t limit)
    -> std::optional<std::vector<std::vector<TermValue>>>;

// Which of `candidates` can hold where every one of `conditions` does, each
// asked about alone.
[[nodiscard]] auto PossibleAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> candidates) -> std::vector<bool>;

// Which of `ranked` are kept, each in turn where it can hold with every one of
// `conditions` and those kept before it (LRM 18.5.13.1); none where
// `conditions` cannot hold together.
[[nodiscard]] auto KeptAmong(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> ranked) -> std::optional<std::vector<bool>>;

// The largest value each of `numbers`, at most a word wide, takes where every
// one of `conditions` holds, read as unsigned and asked about alone; none where
// they cannot hold together.
[[nodiscard]] auto LargestOfEach(
    ConstraintTerms& terms, std::span<const TermId> conditions,
    std::span<const TermId> numbers)
    -> std::optional<std::vector<std::uint64_t>>;

}  // namespace lyra::runtime
