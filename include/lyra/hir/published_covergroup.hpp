#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <vector>

#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

struct PublishedCovergroupFormal {
  std::string name;
  TypeId type;
  ParamDirection direction = ParamDirection::kInput;

  auto operator==(const PublishedCovergroupFormal&) const -> bool = default;
};

struct PublishedCoverpoint {
  TypeId value_type;
  ClassId library_class;

  auto operator==(const PublishedCoverpoint&) const -> bool = default;
};

// What another unit needs of a covergroup it names (LRM 26.3): its formals as
// declared, the formals of its `sample`, its coverpoints with the classes that
// count them, how many crosses it declares, the method of the class embedding
// it that makes its instance, the covergroup it extends, and the scope whose
// instance it belongs to (LRM 6.22), none where it belongs to none. Everything
// the step to MIR makes of a covergroup is a function of these, so a unit
// naming it makes what the declaring unit makes.
struct PublishedCovergroup {
  support::DefPath path;
  std::vector<PublishedCovergroupFormal> formals;
  std::vector<PublishedCovergroupFormal> sample_formals;
  std::optional<ClassMethodTarget> factory;
  std::vector<PublishedCoverpoint> coverpoints;
  std::uint32_t cross_count = 0;
  std::optional<CovergroupId> base;
  std::optional<support::DefPath> instance_scope;

  auto operator==(const PublishedCovergroup&) const -> bool = default;
};

// The method of a class embedding a covergroup that makes the covergroup's
// instance (LRM 19.4.1): virtual, so the `new` a class writes for its embedded
// covergroup makes the extension a class extending it declares. It is a method
// of the class's signature, named by the covergroup's name, which an
// extension shares, and by a space no identifier holds (LRM 5.6.1).
[[nodiscard]] inline auto CovergroupFactoryName(
    const support::DefPath& covergroup) -> std::string {
  return std::string{"make "} +
         std::get<support::ClassStep>(covergroup.data.back()).name;
}

}  // namespace lyra::hir
