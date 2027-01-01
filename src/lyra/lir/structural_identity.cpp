#include "lyra/lir/structural_identity.hpp"

#include <bit>
#include <cstdint>

#include "lyra/base/structural_walk.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/stable_hash/stable_hasher.hpp"
#include "lyra/support/library_trait.hpp"

namespace lyra::lir {
namespace {

// Hashes what a unit is made of. A type this states no reading of and the walk
// cannot take apart does not compile, so nothing a unit holds is left out of
// its identity. What an id names is read where the unit holds it. A piece of
// source is its number alone, and where it lies is no part of the unit.
class Reader : public stable_hash::StableHasher {
 public:
  using stable_hash::StableHasher::Interpret;

  // Two zeros compare equal and compile to different bytes, and a NaN compares
  // equal to nothing, so a real is its bits.
  void Interpret(double value) {
    AddNumber(std::bit_cast<std::uint64_t>(value));
  }

  // A trait is one object the library declares, at an address that differs from
  // one run to the next.
  void Interpret(const support::LibraryTrait* trait) {
    AddText(trait->name);
  }

  template <typename T>
  void Interpret(const T&) = delete;
};

}  // namespace

auto IdentityOf(const CompilationUnit& unit) -> stable_hash::Fingerprint {
  Reader identity;
  base::WalkStructure(identity, unit);
  return identity.Finish();
}

}  // namespace lyra::lir
