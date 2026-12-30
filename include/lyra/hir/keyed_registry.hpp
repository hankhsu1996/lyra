#pragma once

#include <cstddef>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include "lyra/base/fields.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/specialization_name.hpp"

namespace lyra::hir {

// The declarations of one kind one compilation unit names -- a class, a
// covergroup, the class of a scope, a namespace -- each under the key every
// unit names it by, which starts with the declaring unit, and with what it
// declares. The first time a key enters it is given an identity, which every
// later name of the same key lands on, so one declaration is one identity here
// whichever unit declares it and however the name reaching it was written.
// This is the one place a key becomes an identity, as rustc maps a crate
// number read from metadata to its own once, where it decodes it.
//
// What a declaration declares may arrive after its identity: a name can reach
// a declaration before it is settled (LRM 8.27), so the content of an entry is
// set once, at some point after it enters.
template <typename Key, typename Id, typename Content>
class KeyedRegistry {
 public:
  explicit KeyedRegistry(std::string unit_name)
      : unit_name_(std::move(unit_name)) {
  }

  // The identity `key` has here, and whether it entered just now, in which
  // case its content is still to be set.
  auto Enter(Key key) -> std::pair<Id, bool> {
    if (const std::optional<Id> known = keys_.Find(key)) {
      return {*known, false};
    }
    const Id id = keys_.Intern(std::move(key));
    contents_.Declare();
    return {id, true};
  }

  // The identity `key` has here, where it has entered.
  [[nodiscard]] auto Find(const Key& key) const -> std::optional<Id> {
    return keys_.Find(key);
  }

  [[nodiscard]] auto KeyOf(Id id) const -> const Key& {
    return keys_.Get(id);
  }

  // Whether this unit declares what `id` names, rather than reaching it in
  // another.
  [[nodiscard]] auto IsOwn(Id id) const -> bool {
    return DeclaresItself(unit_name_, keys_.Get(id));
  }

  [[nodiscard]] auto UnitName() const -> const std::string& {
    return unit_name_;
  }

  void SetContent(Id id, Content content) {
    contents_.Define(id, std::move(content));
  }

  [[nodiscard]] auto HasContent(Id id) const -> bool {
    return contents_.IsDefined(id);
  }

  [[nodiscard]] auto ContentOf(Id id) const -> const Content& {
    return contents_.Get(id);
  }

  [[nodiscard]] auto Ids() const -> base::IdRange<Id> {
    return keys_.Ids();
  }

  [[nodiscard]] auto size() const -> std::size_t {
    return keys_.size();
  }

  [[nodiscard]] auto empty() const -> bool {
    return keys_.empty();
  }

  // What this unit declares, and what it reaches in other units, each in the
  // order it entered.
  [[nodiscard]] auto OwnIds() const -> std::vector<Id> {
    return Where(true);
  }
  [[nodiscard]] auto ImportedIds() const -> std::vector<Id> {
    return Where(false);
  }

  auto operator==(const KeyedRegistry&) const -> bool = default;

  // A structural walk reads what equality compares.
  static constexpr std::size_t kFieldCount = 3;

 private:
  friend struct base::FieldAccess;

  [[nodiscard]] auto Where(bool own) const -> std::vector<Id> {
    std::vector<Id> ids;
    for (const Id id : Ids()) {
      if (IsOwn(id) == own) ids.push_back(id);
    }
    return ids;
  }

  std::string unit_name_;
  base::Interner<Key, Id, typename Key::Hash> keys_;
  base::Registry<Content, Id> contents_;
};

}  // namespace lyra::hir
