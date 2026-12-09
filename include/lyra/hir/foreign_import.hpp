#pragma once

#include <cstddef>
#include <functional>
#include <string>
#include <vector>

#include "lyra/hir/type_id.hpp"
#include "lyra/support/dpi_abi.hpp"

namespace lyra::hir {

// One formal of a DPI-C subroutine as the boundary presents it (LRM 35.5.6,
// Annex H): the SV type whose values cross, what a value of it is presented to
// C as, how it is handed over, and its direction (LRM 35.5.1.2), which decides
// whether the boundary copies the value in, back, or both. For an open array
// `sv_type` and `representation` are the element's, since the declaration
// fixes nothing else about the actual's shape (LRM 35.6.1.1).
struct DpiParamAbi {
  TypeId sv_type{};
  support::DpiRepresentation representation{
      .dimensions = {}, .element = support::DpiScalarAbi::kVoid};
  support::DpiPassing passing = support::DpiByValue{};
  support::DpiDirection direction = support::DpiDirection::kInput;

  auto operator==(const DpiParamAbi&) const -> bool = default;
};

// A subroutine declared `import "DPI-C"` (LRM 35.4). It has no SV body, so it
// is a bodyless external callable, not a body-bearing structural subroutine.
// Its name is the one it declares, as a hierarchical name writes it (LRM
// 23.6). The foreign linkage name, the pure property, whether it is a task or a
// function (LRM 35.5), whether it is a context import (LRM 35.5.3), and the ABI
// projection of the signature are resolved once here (where slang types are
// available) and are the sole downstream source for the import; no layer below
// reads slang.
//
// The record is self-contained: it names the foreign symbol and states how each
// value crosses, and nothing in it refers to the scope or the unit the
// declaration was written in. That is what lets a unit hold its own entry for
// an import declared in a package or at `$unit` scope, identical to the one the
// declaring unit holds.
struct ForeignImportDecl {
  std::string name;
  std::string foreign_name;
  bool is_pure = false;
  bool is_task = false;
  bool is_context = false;
  support::DpiScalarAbi ret_abi = support::DpiScalarAbi::kVoid;
  TypeId ret_sv_type{};
  std::vector<DpiParamAbi> params;

  auto operator==(const ForeignImportDecl&) const -> bool = default;

  // Every declaration of one C identifier agrees on the signature (LRM
  // 35.5.4), so records stating one import share the identifier, and it alone
  // is hashed.
  struct Hash {
    auto operator()(const ForeignImportDecl& decl) const -> std::size_t {
      return std::hash<std::string>{}(decl.foreign_name);
    }
  };
};

}  // namespace lyra::hir
