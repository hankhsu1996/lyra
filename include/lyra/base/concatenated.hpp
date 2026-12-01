#pragma once

#include <algorithm>
#include <array>
#include <cstddef>

namespace lyra {

// The rows of each of `lists`, laid end to end, at compile time: how a table
// is put together out of the tables of the parts it lists in turn.
template <typename Row, std::size_t... kSizes>
consteval auto Concatenated(const std::array<Row, kSizes>&... lists)
    -> std::array<Row, (kSizes + ...)> {
  std::array<Row, (kSizes + ...)> rows{};
  std::size_t at = 0;
  ((std::ranges::copy(lists, rows.begin() + at), at += lists.size()), ...);
  return rows;
}

}  // namespace lyra
