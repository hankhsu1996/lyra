#include "lyra/support/library_decl.hpp"

#include <algorithm>
#include <cstddef>
#include <optional>
#include <span>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/support/library_trait.hpp"
#include "lyra/support/movability.hpp"

namespace lyra::support {

auto IsHeldValue(LibraryDecl decl) -> bool {
  const LibraryHolding& holding = DeclarationOf(decl).holding;
  return std::holds_alternative<DomainObject>(holding) ||
         std::holds_alternative<LaidOutByType>(holding);
}

auto IsLaidOutByItsType(LibraryDecl decl) -> bool {
  return std::holds_alternative<LaidOutByType>(DeclarationOf(decl).holding);
}

auto TraitsOf(LibraryDecl decl) -> std::span<const TraitImplementation> {
  const auto* laid_out =
      std::get_if<LaidOutByType>(&DeclarationOf(decl).holding);
  if (laid_out == nullptr) {
    return {};
  }
  return laid_out->implements;
}

auto IsAddressOnly(LibraryDecl decl) -> bool {
  if (ObjectStorageOf(decl).has_value()) {
    return false;
  }
  switch (DeclarationOf(decl).movability) {
    case Movability::kImmovable:
      return true;
    case Movability::kCopyable:
    case Movability::kMovable:
      return false;
  }
  throw InternalError("support: unknown movability");
}

auto ParamOf(LibraryDecl decl, LibraryParam param)
    -> std::optional<std::size_t> {
  const std::span<const LibraryParam> params = DeclarationOf(decl).params;
  const auto found = std::ranges::find(params, param);
  if (found == params.end()) {
    return std::nullopt;
  }
  return static_cast<std::size_t>(found - params.begin());
}

auto TakesAType(LibraryParam param) -> bool {
  switch (param) {
    case LibraryParam::kType:
    case LibraryParam::kElement:
    case LibraryParam::kIndex:
    case LibraryParam::kValue:
    case LibraryParam::kSink:
      return true;
    case LibraryParam::kMutability:
      return false;
  }
  throw InternalError("support: unknown library parameter");
}

}  // namespace lyra::support
