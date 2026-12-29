#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/type.hpp"

namespace lyra::lowering::ast_to_hir {

// The resolved shape of an instance array: the range each dimension declares,
// outermost first, and every element in row-major order of its positions. The
// range is what the declaration states and what the member's type carries; how
// many elements it has is derived from it, since everything below reaches an
// element by position. Every element takes the one assignment its
// instantiation wrote (LRM 23.3.2), but something written elsewhere may reach
// one of them (LRM 23.10.1, 23.11, 33.4), so each names its own unit.
struct InstanceArrayShape {
  std::vector<slang::ConstantRange> ranges;
  std::vector<const slang::ast::InstanceSymbol*> elements;
};

namespace detail {

inline void CollectElements(
    const slang::ast::Symbol& level,
    std::vector<const slang::ast::InstanceSymbol*>& out) {
  if (const auto* inst = level.as_if<slang::ast::InstanceSymbol>()) {
    out.push_back(inst);
    return;
  }
  for (const slang::ast::Symbol* element :
       level.as<slang::ast::InstanceArraySymbol>().elements) {
    CollectElements(*element, out);
  }
}

}  // namespace detail

// Whether `array` is an array of primitive instances -- gates, switches or
// user-defined primitives (LRM 28.3.6) -- rather than of instances of a design
// element: each element is then a primitive instance of its own, which opens
// no scope and is no member anything reaches by name.
inline auto HoldsPrimitives(const slang::ast::InstanceArraySymbol& array)
    -> bool {
  const slang::ast::Symbol* level = &array;
  while (const auto* nested = level->as_if<slang::ast::InstanceArraySymbol>()) {
    if (nested->elements.empty()) {
      return false;
    }
    level = nested->elements.front();
  }
  return level->kind == slang::ast::SymbolKind::PrimitiveInstance;
}

// Resolves a (possibly multi-dimensional) instance array to its shape. A
// zero-element dimension (`Child c[0:-1]`, LRM 23.3.2) has no element to
// descend into or to name the unit from and constructs nothing, so the array
// contributes no member: nullopt. An array of primitive instances constructs
// no instance of a design element either (LRM 28.3.6), so it contributes none.
// The declaration pass (which assigns each array member its identity) and the
// member-population pass (which builds the member) resolve the shape through
// this one predicate, so the identity a reference resolves through and the
// member the body builds cannot drift.
inline auto ResolveInstanceArrayShape(
    const slang::ast::InstanceArraySymbol& array)
    -> std::optional<InstanceArrayShape> {
  if (HoldsPrimitives(array)) {
    return std::nullopt;
  }
  std::vector<slang::ConstantRange> ranges;
  const slang::ast::Symbol* level = &array;
  while (level->kind == slang::ast::SymbolKind::InstanceArray) {
    const auto& arr = level->as<slang::ast::InstanceArraySymbol>();
    if (arr.elements.empty()) {
      return std::nullopt;
    }
    ranges.push_back(arr.range);
    level = arr.elements.front();
  }
  InstanceArrayShape shape{.ranges = std::move(ranges), .elements = {}};
  detail::CollectElements(array, shape.elements);
  return shape;
}

// The one of `elements`, listed in row-major order of their positions under
// `ranges`, that `selects` picks out, a position in each dimension counted from
// the first element of that dimension.
inline auto ElementAt(
    std::span<const slang::ConstantRange> ranges,
    std::span<const slang::ast::InstanceSymbol* const> elements,
    std::span<const std::uint32_t> selects)
    -> const slang::ast::InstanceSymbol& {
  if (selects.size() != ranges.size()) {
    throw InternalError(
        "ElementAt: one element of a set is picked out by a position in every "
        "dimension");
  }
  std::size_t position = 0;
  for (std::size_t d = 0; d < selects.size(); ++d) {
    position = (position * ranges[d].width()) + selects[d];
  }
  if (position >= elements.size()) {
    throw InternalError(
        "ElementAt: a position picks out an element the set holds");
  }
  return *elements[position];
}

// The ranges a set of instances is declared over -- an instance array's, or an
// interface port's (LRM 23.3.2, 25.3) -- outermost first, as HIR states a
// range.
inline auto DeclaredRanges(std::span<const slang::ConstantRange> ranges)
    -> std::vector<hir::UnpackedRange> {
  std::vector<hir::UnpackedRange> declared;
  declared.reserve(ranges.size());
  for (const slang::ConstantRange& dim : ranges) {
    declared.push_back(
        hir::UnpackedRange{.left = dim.left, .right = dim.right});
  }
  return declared;
}

// What the scope declaring `instance` declared for it: the instance itself, or
// the whole array it is an element of. A multi-dimensional array nests one
// array symbol per dimension, but the declaration is one member spanning them
// all, and the instance's `arrayPath` carries every index.
inline auto OwnerOfInstance(const slang::ast::InstanceSymbol& instance)
    -> const slang::ast::Symbol& {
  const slang::ast::Symbol* owner = &instance;
  while (owner->getParentScope() != nullptr &&
         owner->getParentScope()->asSymbol().kind ==
             slang::ast::SymbolKind::InstanceArray) {
    owner = &owner->getParentScope()->asSymbol();
  }
  return *owner;
}

}  // namespace lyra::lowering::ast_to_hir
