#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <string>
#include <variant>

#include "lyra/base/hash.hpp"
#include "lyra/base/id.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

using CovergroupId = base::Id<struct CovergroupIdTag>;

// The name every unit gives one covergroup type (LRM 19.3): the unit declaring
// it, the covergroup's path in that unit, and whose it is where the unit is of
// specializations, as a class's key is. Inside one unit a covergroup is named
// by its `CovergroupId`, which the unit's covergroup registry maps to and from
// this key.
struct CovergroupKey {
  std::string unit_name;
  support::DefPath path;
  SpecializationName specialization = {};

  auto operator<=>(const CovergroupKey&) const
      -> std::strong_ordering = default;
  // Two equal keys display alike, which is all a pool needs of a hash; equality
  // decides which key is which.
  struct Hash {
    auto operator()(const CovergroupKey& key) const -> std::size_t {
      std::size_t seed = std::hash<std::string>{}(key.unit_name);
      base::HashField(seed, support::DisplayOf(key.path));
      return seed;
    }
  };
};

// A coverpoint, a cross or a bin construct, by where its declaration holds it:
// the place among a covergroup's coverpoints, among its crosses, and among a
// coverpoint's bin constructs, in the order the source declares them.
struct CoverpointIdTag {
  static constexpr bool kStableWithinBody = true;
};
using CoverpointId = base::Id<CoverpointIdTag>;

struct CrossIdTag {
  static constexpr bool kStableWithinBody = true;
};
using CrossId = base::Id<CrossIdTag>;

struct BinConstructIdTag {
  static constexpr bool kStableWithinBody = true;
};
using BinConstructId = base::Id<BinConstructIdTag>;

// A coverpoint or a cross (LRM 19.5, 19.6): the covergroup declaring it and
// its place there, whichever unit declares the covergroup, as a member of a
// class is named by the class and its place.
struct CoverpointRef {
  CovergroupId covergroup;
  CoverpointId coverpoint;

  auto operator<=>(const CoverpointRef&) const
      -> std::strong_ordering = default;
};

struct CrossRef {
  CovergroupId covergroup;
  CrossId cross;

  auto operator<=>(const CrossRef&) const -> std::strong_ordering = default;
};

using CoverageItemRef = std::variant<CoverpointRef, CrossRef>;

// A method every covergroup has (LRM 19.8), and every coverpoint and cross of
// one where it applies: `get_coverage` and `get_inst_coverage` of each, and
// `sample`, `set_inst_name`, `start` and `stop` of the covergroup.
enum class CovergroupMethod : std::uint8_t {
  kSample,
  kGetCoverage,
  kGetInstCoverage,
  kSetInstName,
  kStart,
  kStop,
};

}  // namespace lyra::hir
