#pragma once

#include <cstddef>
#include <format>
#include <string>
#include <utility>

#include "lyra/base/fields.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/segmented_vector.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/support/linkage.hpp"

namespace lyra::lir {

// What a function is said to be where it is declared, before its body exists,
// so what names it first already knows it, as an LLVM function's declaration
// carries its name, its linkage and `nounwind`, and rustc answers a callee's
// symbol and `FnAbi::can_unwind` apart from its body. `name` is unique across
// the unit, being the symbol the function is emitted and linked under.
struct FunctionDecl {
  std::string name;
  support::Linkage linkage = support::Linkage::kExternal;
  // Whether a call of it can be unwound out of.
  bool can_unwind = true;
  // Whether every call of it stays a call.
  bool never_inline = false;
};

// The functions of a unit, each declared and defined later by its body, as an
// LLVM module holds a function whether or not it has a body yet. Neither a
// declaration nor a body moves while the registry grows, so a reference to one
// stays good while more are declared.
class FunctionRegistry {
 public:
  auto Declare(FunctionDecl declaration) -> FunctionId {
    declarations_.push_back(std::move(declaration));
    return functions_.Declare();
  }

  void Define(FunctionId id, Function function) {
    functions_.Define(id, std::move(function));
  }

  // Declares a function and defines it in one step, for one nothing names
  // before its body exists.
  auto Add(FunctionDecl declaration, Function function) -> FunctionId {
    const FunctionId id = Declare(std::move(declaration));
    Define(id, std::move(function));
    return id;
  }

  [[nodiscard]] auto Declaration(FunctionId id) const -> const FunctionDecl& {
    if (id.value >= declarations_.size()) {
      throw InternalError(
          std::format(
              "lir: function {} is out of range; the unit declares {} -- "
              "please report this as a bug",
              id.value, declarations_.size()));
    }
    return declarations_[id.value];
  }

  [[nodiscard]] auto Get(FunctionId id) const -> const Function& {
    return functions_.Get(id);
  }

  [[nodiscard]] auto IsDefined(FunctionId id) const -> bool {
    return functions_.IsDefined(id);
  }

  [[nodiscard]] auto size() const -> std::size_t {
    return functions_.size();
  }

  [[nodiscard]] auto Ids() const -> base::IdRange<FunctionId> {
    return functions_.Ids();
  }

  [[nodiscard]] auto begin() const
      -> base::Registry<Function, FunctionId>::Iterator {
    return functions_.begin();
  }

  [[nodiscard]] auto end() const
      -> base::Registry<Function, FunctionId>::Iterator {
    return functions_.end();
  }

  // A structural walk reads each function's body and what it is declared as.
  static constexpr std::size_t kFieldCount = 2;

 private:
  friend struct base::FieldAccess;

  base::Registry<Function, FunctionId> functions_;
  base::SegmentedVector<FunctionDecl> declarations_;
};

}  // namespace lyra::lir
