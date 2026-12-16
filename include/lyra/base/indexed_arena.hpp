#pragma once

#include <algorithm>
#include <cstddef>
#include <functional>
#include <optional>
#include <unordered_map>
#include <utility>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/id_range.hpp"

namespace lyra::base {

// A pool of `T` in the order it was given, as `Arena` is, in which an element
// is also found by a key read off it: the declarations of a scope in the order
// the scope places them, each found by the name it is declared under, as rustc
// keeps a type's associated items in definition order beside an index by name
// (`ty::AssocItems`). Asking for one element costs that element, never the
// count of the others.
//
// `KeyOf` says what an element is found by: `KeyOf::Key` is the key's type,
// `KeyOf::Hash` hashes it, and `KeyOf{}(element)` reads it. Where two elements
// carry one key, the first is the one found, and the later keeps its position.
//
// The index follows from the elements and says nothing they do not, so two
// pools holding the same elements in the same order are equal, and nothing
// walking one sees it.
template <typename T, typename Id, typename KeyOf>
class IndexedArena {
 public:
  using Key = typename KeyOf::Key;

  auto Add(T value) -> Id {
    const Id id = items_.Add(std::move(value));
    index_.try_emplace(KeyOf{}(items_.Get(id)), id);
    return id;
  }

  // The element found by `key`, or nothing where none carries it, as
  // indexmap's `get_index_of`.
  [[nodiscard]] auto IdOf(const Key& key) const -> std::optional<Id> {
    if (const auto it = index_.find(key); it != index_.end()) {
      return it->second;
    }
    return std::nullopt;
  }

  [[nodiscard]] auto Get(Id id) const -> const T& {
    return items_.Get(id);
  }

  [[nodiscard]] auto size() const -> std::size_t {
    return items_.size();
  }

  [[nodiscard]] auto empty() const -> bool {
    return items_.empty();
  }

  // The identities this pool has handed out, for a consumer that walks what it
  // holds.
  [[nodiscard]] auto Ids() const -> IdRange<Id> {
    return items_.Ids();
  }

  [[nodiscard]] auto begin() const {
    return items_.begin();
  }

  [[nodiscard]] auto end() const {
    return items_.end();
  }

  [[nodiscard]] auto operator==(const IndexedArena& other) const -> bool {
    return items_ == other.items_;
  }

 private:
  Arena<T, Id> items_;
  std::unordered_map<Key, Id, typename KeyOf::Hash> index_;
};

// The elements of `arena` in the order of their keys rather than the order they
// were given. A pool gathered from several sources takes this, since its order
// of arrival is no fact of what it holds.
template <typename T, typename Id, typename KeyOf>
auto InKeyOrder(const IndexedArena<T, Id, KeyOf>& arena)
    -> IndexedArena<T, Id, KeyOf> {
  std::vector<const T*> elements;
  elements.reserve(arena.size());
  for (const T& element : arena) {
    elements.push_back(&element);
  }
  std::ranges::sort(
      elements, std::less<>{},
      [](const T* element) -> const typename KeyOf::Key& {
        return KeyOf{}(*element);
      });
  IndexedArena<T, Id, KeyOf> ordered;
  for (const T* element : elements) {
    ordered.Add(*element);
  }
  return ordered;
}

// Finds an element by its `name`, a `K`.
template <typename K>
struct ByName {
  using Key = K;
  using Hash = std::hash<K>;

  template <typename T>
  auto operator()(const T& element) const -> const K& {
    return element.name;
  }
};

// Finds an element by its `id`, a `K` some other pool handed out.
template <typename K>
struct ById {
  using Key = K;
  using Hash = std::hash<K>;

  template <typename T>
  auto operator()(const T& element) const -> const K& {
    return element.id;
  }
};

}  // namespace lyra::base
