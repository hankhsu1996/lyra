#pragma once

#include <optional>
#include <string>
#include <string_view>
#include <unordered_map>

#include "lyra/runtime/scope_holder.hpp"

namespace lyra::runtime {

class RuntimeEffects;
class Scope;

// The scopes a running simulation has handed to foreign code as `svScope`
// handles (LRM 35.5.3, Annex H.9.3), with what foreign code asked of each: a
// constructed scope, a package, or a compilation unit. Foreign code obtains a
// handle only from the C layer -- the current scope, the one a replacement
// displaced, the one a name finds -- so a handle is valid iff it was handed out
// here, which is checked without reading through a pointer the foreign side
// supplied. A scope has one handle however often it is handed out, since
// foreign code compares them.
//
// Nothing is walked or named ahead of a question, so a run that asks nothing
// pays nothing for being askable: a handle's name is composed the first time it
// is asked for and kept for the rest of the run, since the foreign side holds
// the characters it was given, and a name is found by descending the tree from
// the root along the parts the name is made of.
class DpiScopeHandles {
 public:
  DpiScopeHandles(Scope& root, RuntimeEffects& effects);

  // The handle foreign code holds `scope` by.
  auto Issue(const ScopeHolder& scope) -> void*;

  // The scope `handle` was handed out for, or null for an address that is no
  // handle.
  [[nodiscard]] auto Find(const void* handle) const -> const ScopeHolder*;

  // The fully qualified name of a handed-out scope, stable for the run; null
  // for an address that is no handle.
  [[nodiscard]] auto NameOf(const void* handle) -> const char*;

  // The scope a fully qualified name names, or none where none carries it (LRM
  // Annex H.9.3): one of the tree, or a package by its full name or by its name
  // alone, where no scope of the tree has it. Finding one does not hand it out.
  [[nodiscard]] auto ScopeOfName(std::string_view name) const
      -> std::optional<ScopeHolder>;

  // `svPutUserData` (Annex H): store `data` under `key` for the scope `handle`
  // names. Returns 0 on success, -1 for an address that is no handle, null data
  // (which Annex H.9.3 makes illegal to pass) or a null key.
  auto PutUserData(const void* handle, void* key, void* data) -> int;

  // `svGetUserData` (Annex H): the pointer previously stored under `key` for
  // the scope `handle` names, or null where nothing was. Only a handed-out
  // scope and a non-null key are ever stored under, so every invalid pair finds
  // nothing.
  [[nodiscard]] auto GetUserData(const void* handle, void* key) const -> void*;

 private:
  // A scope handed out, whose handle is the address of this, with its name once
  // that has been asked for.
  struct IssuedScope {
    ScopeHolder scope;
    std::optional<std::string> name = std::nullopt;
    std::unordered_map<void*, void*> user_data = {};
  };

  Scope* root_;
  RuntimeEffects* effects_;
  // Each scope handed out, by the address the run knows it by, and again by the
  // handle foreign code holds.
  std::unordered_map<const void*, IssuedScope> issued_;
  std::unordered_map<const void*, IssuedScope*> by_handle_;
};

}  // namespace lyra::runtime
