#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::mir {

// Which aggregate a record declares: a structure (LRM 7.2), whose members each
// hold storage of their own, or a union (LRM 7.3), untagged or tagged, whose
// members are read and written through one storage.
enum class RecordKind : std::uint8_t {
  kStruct,
  kUnion,
  kTaggedUnion,
};

// A member of a structure its type declares random (LRM 18.4): which member,
// and whether `rand` or `randc`.
struct RandomMember {
  base::ComponentIndex position;
  support::RandomQualifier qualifier = support::RandomQualifier::kRand;
};

// A structure's members, in declaration order, each storage of its own, and
// those its type declares random, in the same order. A qualifier is the
// member's declaration's, as clang keeps `mutable` on a field's, so a body
// built from the record alone reads it.
struct StructRecord {
  std::vector<TypeId> members;
  std::vector<RandomMember> random;
};

// An untagged union: one storage, an integral value of as many positions as
// its widest member has, and its members, in declaration order, each a typed
// view of that storage's first positions (LRM 7.3). The members are what the
// union is read and written through; the storage is the one component a field
// step reaches.
struct UnionRecord {
  TypeId storage;
  std::vector<TypeId> members;
};

// A tagged union's members, in declaration order, overlaid at its start, then
// its tag (LRM 7.3.2).
struct TaggedUnionRecord {
  std::vector<TypeId> members;
};

// How a record's members lie. A record of the language's own values lies as
// the target chooses, since only this program reads it. A record C code reads
// lies as a C compiler lays out a structure of its members (LRM Annex H.7.8),
// as clang lays out a `RecordDecl` under the C rule and rustc an ADT marked
// `repr(C)`. The user's C defines that structure itself (H.7.2), under the
// name the source declared its type with where it declared one.
struct LanguageLayout {
  auto operator==(const LanguageLayout&) const -> bool = default;
};

struct CLayout {
  std::optional<std::string> declared_name;

  auto operator==(const CLayout&) const -> bool = default;
};

using RecordLayout = std::variant<LanguageLayout, CLayout>;

// A structure or a union a unit declares, as clang's record declaration is
// either: which declaration of its unit it is, which is what another unit
// reaches it by, what the aggregate holds, and how its members lie. Its
// methods are declarations of the unit's table that name it as their owner, as
// rustc's derived implementation is an item beside the definition it derives
// from, since a method reaches the record's own members.
struct RecordDecl {
  // The unit that defines the record, where it is another unit's. Such a
  // record is declared here as that unit published it, and its methods are
  // that unit's: this unit declares each of them and defines none.
  std::optional<std::string> defining_unit;
  // Which of the specializations sharing `defining_unit` declares it, as a
  // class says of itself (`Class::specialization`).
  std::optional<std::string> specialization = std::nullopt;
  support::DefPath path;
  std::variant<StructRecord, UnionRecord, TaggedUnionRecord> shape;
  RecordLayout layout = LanguageLayout{};
};

// Which aggregate `record` declares.
[[nodiscard]] inline auto KindOf(const RecordDecl& record) -> RecordKind {
  return std::visit(
      Overloaded{
          [](const StructRecord&) { return RecordKind::kStruct; },
          [](const UnionRecord&) { return RecordKind::kUnion; },
          [](const TaggedUnionRecord&) { return RecordKind::kTaggedUnion; }},
      record.shape);
}

// The components a field step on a value of `record` reaches, by position: a
// structure's members, an untagged union's one storage, a tagged union's
// members.
[[nodiscard]] inline auto ComponentsOf(const RecordDecl& record)
    -> std::span<const TypeId> {
  return std::visit(
      Overloaded{
          [](const StructRecord& s) {
            return std::span<const TypeId>(s.members);
          },
          [](const UnionRecord& u) {
            return std::span<const TypeId>(&u.storage, 1);
          },
          [](const TaggedUnionRecord& t) {
            return std::span<const TypeId>(t.members);
          }},
      record.shape);
}

// The members of the aggregate `record` declares, in declaration order: a
// structure's components, and the members a union is read through.
[[nodiscard]] inline auto MembersOf(const RecordDecl& record)
    -> std::span<const TypeId> {
  return std::visit(
      Overloaded{
          [](const StructRecord& s) {
            return std::span<const TypeId>(s.members);
          },
          [](const UnionRecord& u) {
            return std::span<const TypeId>(u.members);
          },
          [](const TaggedUnionRecord& t) {
            return std::span<const TypeId>(t.members);
          }},
      record.shape);
}

}  // namespace lyra::mir
