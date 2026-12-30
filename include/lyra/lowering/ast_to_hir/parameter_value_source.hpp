#pragma once

#include <optional>
#include <unordered_map>
#include <vector>

#include <slang/text/SourceLocation.h>

#include "lyra/hir/constant_value.hpp"

namespace slang::ast {
class ClassType;
class InstanceSymbol;
class ParameterSymbol;
class ValueSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Where the value of a value parameter or a specparam comes from, for the
// objects built from one compiled scope. Settled at elaboration: the code reads
// it as the constant this elaboration settled it to. Supplied at construction:
// whoever builds the object passes it -- an instance's parameter an
// instantiation may assign (LRM 23.10.2), or the index a loop's block was built
// at (LRM 27.4). Computed at construction: its own declaration writes it from a
// supplied value, directly or through another such, so each object computes it
// when built.
enum class ParameterValueSource {
  kSettledAtElaboration,
  kSuppliedAtConstruction,
  kComputedAtConstruction,
};

// Where each value parameter and specparam of an instance's body takes its
// value from, and those its objects are handed, in the order the body declares
// them.
struct ParametersOfInstance {
  std::vector<const slang::ast::ParameterSymbol*> supplied;
  // Where each declaration an object is handed or works out takes its value
  // from, by where the declaration is written. The front end makes a block's
  // parameters, and the index of the loop building it, anew in each block
  // (LRM 27.4), and no copy can be given a value from outside (LRM 27.2,
  // 6.20.4), so every copy of a declaration takes its value from one place.
  // Every declaration missing here is settled at elaboration.
  std::unordered_map<slang::SourceLocation, ParameterValueSource> sources;

  // Where `param`, or any other copy of its declaration, takes its value from.
  [[nodiscard]] auto ValueSourceOf(const slang::ast::ValueSymbol& param) const
      -> ParameterValueSource;
};

// The same for `inst`, read off the body the instance is read through.
[[nodiscard]] auto ParametersOf(const slang::ast::InstanceSymbol& inst)
    -> ParametersOfInstance;

// The constants whose value can differ within one unit -- each an object of it
// is handed or works out, and each a class specialization of it holds (LRM
// 8.25) -- whose every copy holds one value: the copy elaboration made of the
// declaration in each instance or specialization the unit is compiled for, and
// in each block of a loop around it. A read of one may then be compiled as the
// value whichever object or specialization runs it. The values are compared as
// they are compiled, so two reals agree only where every bit does.
class ParametersHeldAlike {
 public:
  // Merges in what the objects of `inst`, an instance the unit is compiled
  // for, hold.
  void MergeIn(const slang::ast::InstanceSymbol& inst);

  // Merges in what `specialization`, one the unit is compiled for, holds.
  void MergeIn(const slang::ast::ClassType& specialization);

  // Whether every copy of the declaration `param` is a copy of holds one value.
  [[nodiscard]] auto HoldsAlike(const slang::ast::ValueSymbol& param) const
      -> bool;

 private:
  // Merges in the value `param`, one copy of its declaration, holds.
  void MergeInValueOf(const slang::ast::ValueSymbol& param);

  // The value every copy of a declaration merged in holds, by where the
  // declaration is written, which every copy shares and no other declaration
  // does; nothing once two copies differ.
  std::unordered_map<slang::SourceLocation, std::optional<hir::ConstantValue>>
      values_;
};

}  // namespace lyra::lowering::ast_to_hir
