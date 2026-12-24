#pragma once

// How a hierarchical name that reaches the run from outside the design -- from
// foreign code (LRM 35.5.3, 38.21) or the run's own command line -- is read
// into the names it is made of, and how one of those names is matched against
// a scope's own. Every reader of such a name reads it here, so a name means
// the same scope whoever is handed it.

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/value/bit_vec.hpp"

namespace lyra::runtime {

class Scope;

// An index a name selects by: a number; a decimal number no 64-bit integer
// holds, as its bits read signed, which selects an entry of an associative
// array indexed by an integral type; or the text of a string literal, which
// selects an entry of one indexed by `string` (LRM 7.8.1, 7.8.4).
using NameIndex = std::variant<std::int64_t, value::BitVec, std::string>;

// One of the names a hierarchical name is made of (LRM 23.6): an identifier,
// and the constant indices selecting one element of what it declares.
struct NamePart {
  // Without the backslash and the white space an escaped identifier is
  // written with, which are no part of it (LRM 5.6.1).
  std::string_view identifier;
  std::vector<NameIndex> indices;
};

// `text` as the string literal a name selects it by, escaped as LRM 5.9 has
// one written, which reading the name takes back to `text`.
[[nodiscard]] auto StringLiteralOf(std::string_view text) -> std::string;

// What a hierarchical name says of where its first part is looked for: nothing,
// which leaves it to whoever looks the name up; the root of the design, by
// beginning with `$root.` (LRM 23.3.1, 23.6); or a package, by beginning with
// its name and `::` (LRM 26.3).
struct BeginsUnstated {};
struct BeginsAtRoot {};
struct BeginsInPackage {
  std::string_view package;
};
using NameBeginning =
    std::variant<BeginsUnstated, BeginsAtRoot, BeginsInPackage>;

struct HierarchicalName {
  NameBeginning beginning;
  std::vector<NamePart> parts;
};

// `text` read as a hierarchical name, none where it is not one.
[[nodiscard]] auto ReadHierarchicalName(std::string_view text)
    -> std::optional<HierarchicalName>;

// The identifier that is all `parts` are, as where a name is a package's name
// alone; none where they have an index or a second part.
[[nodiscard]] auto LoneIdentifierOf(std::span<const NamePart> parts)
    -> std::optional<std::string_view>;

// The identifier `written` spells as a hierarchical name writes it: the text
// itself, or, for an escaped identifier, what lies between the backslash and
// the white space ending it (LRM 5.6.1).
[[nodiscard]] auto IdentifierOf(std::string_view written) -> std::string_view;

// The child of `scope` that `part` names, none where no child is it.
[[nodiscard]] auto ChildNamed(Scope& scope, const NamePart& part) -> Scope*;

// How far `parts` reach down the constructed tree from `from`: the scope the
// longest leading run of them names, `from` itself where none does, and how
// many parts that run is.
struct ScopeReached {
  Scope* scope = nullptr;
  std::size_t parts = 0;
};
[[nodiscard]] auto LongestNamedPrefix(
    Scope& from, std::span<const NamePart> parts) -> ScopeReached;

// The declarations the source named that `innermost` lies in, `innermost`
// included where it is named, outermost first: what a name written inside it
// is made of below the object holding them (LRM 23.6). A scope the source gave
// no name adds none to a name.
[[nodiscard]] auto NamedEnclosingScopes(
    const abi::LexicalScopeRecord* innermost)
    -> std::vector<const abi::LexicalScopeRecord*>;

}  // namespace lyra::runtime
