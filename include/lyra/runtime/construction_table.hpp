#pragma once

#include <cstdint>

#include "lyra/abi/records.hpp"
#include "lyra/value/integral.hpp"

namespace lyra::runtime {

// The entry and the table of the object at `at` among the instantiations of
// `table`.
[[nodiscard]] auto InstantiationEntry(
    const abi::ConstructionTable* table, std::int64_t at) -> abi::ErasedEntry;
[[nodiscard]] auto InstantiationTable(
    const abi::ConstructionTable* table, std::int64_t at)
    -> const abi::ConstructionTable*;

// The entry and the table of the block at place `place` of the generate at
// `generate` in `table`.
[[nodiscard]] auto BlockEntry(
    const abi::ConstructionTable* table, std::int64_t generate,
    std::int64_t place) -> abi::ErasedEntry;
[[nodiscard]] auto BlockTable(
    const abi::ConstructionTable* table, std::int64_t generate,
    std::int64_t place) -> const abi::ConstructionTable*;

// The value of the elaboration constant at `at` in `table`.
[[nodiscard]] auto ElaborationConstant(
    const abi::ConstructionTable* table, std::int64_t at) -> value::Int;

// The address of the record of where the first piece of the text supplied to
// the scope's definition from outside it lies for the object `table` builds,
// the others' following it in order. The code knows how many there are, which
// is all it reads, so where they are is handed over erased.
[[nodiscard]] auto SuppliedPositions(const abi::ConstructionTable* table)
    -> const void*;

}  // namespace lyra::runtime
