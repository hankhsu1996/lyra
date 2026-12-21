#pragma once

#include <cstddef>
#include <utility>
#include <vector>

namespace lyra::base {

// Keeps the elements of `list` that `keeps` answers true for, in their order,
// moving each down over those it answered false for, as Rust's
// `Vec::retain_mut` does. Unlike `std::erase_if`, `keeps` may change the
// element it is handed, or take it, and the list keeps the storage it had.
// What is left past the kept ones is dropped from the back, as `retain_mut`
// truncates, so a list that keeps everything, an empty one above all, pays
// for no more than its walk.
template <typename T, typename Keeps>
void RetainMut(std::vector<T>& list, const Keeps& keeps) {
  std::size_t kept = 0;
  for (std::size_t at = 0; at < list.size(); ++at) {
    if (!keeps(list[at])) continue;
    if (kept != at) list[kept] = std::move(list[at]);
    ++kept;
  }
  while (list.size() > kept) list.pop_back();
}

}  // namespace lyra::base
