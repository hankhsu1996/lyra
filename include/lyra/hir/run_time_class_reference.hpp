#pragma once

#include <cstddef>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/instance_position.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::hir {

// The run-time class of the class `cls` applied to the instances at `positions`
// among those the specialization naming it is applied to, in `cls`'s order of
// them. `pattern` is what the program states of it where `cls` is a
// specialization's, and absent where an instance declares `cls`.
struct RunTimeClassOnInstances {
  ClassKey cls;
  std::optional<RunTimeClassPattern> pattern;
  std::vector<InstancePosition> positions;

  auto operator==(const RunTimeClassOnInstances&) const -> bool = default;
};

// A run-time class as a specialization names it (LRM 8.25): one the run loads,
// of a class on instances, or one of no instance, which the program states.
using RunTimeClassReference =
    std::variant<RunTimeClassOnInstances, ProgramRunTimeClass>;

struct RunTimeClassReferenceHash {
  auto operator()(const RunTimeClassReference& reference) const -> std::size_t {
    std::size_t seed = reference.index();
    std::visit(
        Overloaded{
            [&](const RunTimeClassOnInstances& of) {
              base::HashCombine(seed, ClassKey::Hash{}(of.cls));
              if (of.pattern.has_value()) {
                base::HashField(seed, of.pattern->specialization);
              }
              for (const InstancePosition position : of.positions) {
                base::HashField(seed, position.value);
              }
            },
            [&](const ProgramRunTimeClass& of) {
              base::HashField(seed, of.specialization);
              base::HashField(seed, of.class_path);
            }},
        reference);
    return seed;
  }
};

// The run-time classes the bodies of a class a namespace holds reference, each
// kept once however many of them name it.
using RunTimeClassReferences = base::Interner<
    RunTimeClassReference, RunTimeClassReferenceId, RunTimeClassReferenceHash>;

}  // namespace lyra::hir
