#pragma once

#include <cstdint>
#include <optional>
#include <string>
#include <utility>

#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/with_clause_depth.hpp"

namespace lyra::hir {

// The methods LRM 7.12 defines on every unpacked array that evaluate an
// expression at each entry: what a `with` clause answers for it, or the
// element itself where the call writes none (LRM 7.12.1). Only a layer that
// still holds the clause's expression can write that evaluation, so no layer
// below names these.
enum class ArrayIteratorMethod : std::uint8_t {
  kSort,
  kRsort,
  kSum,
  kProduct,
  kAnd,
  kOr,
  kXor,
  kFind,
  kFindIndex,
  kFindFirst,
  kFindFirstIndex,
  kFindLast,
  kFindLastIndex,
  kMin,
  kMax,
  kUnique,
  kUniqueIndex,
  kMap,
};

// The operator a reduction method folds the values it reduces by (LRM 7.12.3),
// and none for a method that reduces nothing.
constexpr auto ReducingOperator(ArrayIteratorMethod method)
    -> std::optional<BinaryOp> {
  switch (method) {
    case ArrayIteratorMethod::kSum:
      return BinaryOp::kAdd;
    case ArrayIteratorMethod::kProduct:
      return BinaryOp::kMul;
    case ArrayIteratorMethod::kAnd:
      return BinaryOp::kBitwiseAnd;
    case ArrayIteratorMethod::kOr:
      return BinaryOp::kBitwiseOr;
    case ArrayIteratorMethod::kXor:
      return BinaryOp::kBitwiseXor;
    case ArrayIteratorMethod::kSort:
    case ArrayIteratorMethod::kRsort:
    case ArrayIteratorMethod::kFind:
    case ArrayIteratorMethod::kFindIndex:
    case ArrayIteratorMethod::kFindFirst:
    case ArrayIteratorMethod::kFindFirstIndex:
    case ArrayIteratorMethod::kFindLast:
    case ArrayIteratorMethod::kFindLastIndex:
    case ArrayIteratorMethod::kMin:
    case ArrayIteratorMethod::kMax:
    case ArrayIteratorMethod::kUnique:
    case ArrayIteratorMethod::kUniqueIndex:
    case ArrayIteratorMethod::kMap:
      return std::nullopt;
  }
  std::unreachable();
}

// An array method's `with` clause (LRM 7.12, Syntax 7-5). `depth` names this
// clause among those enclosing it; the element (`item`) and its index
// (`item.index`) are referenced inside `expr` by that depth and role, so a
// clause nested in `expr` that reads an outer iterator still names the outer
// clause. `element_name` is the source iterator name, kept so the loop's
// element variable reads as the source named it.
struct WithClause {
  WithClauseDepth depth;
  std::string element_name;
  ExprId expr;

  auto operator==(const WithClause&) const -> bool = default;
};

}  // namespace lyra::hir
