#pragma once

// The type parameters, defparams and param assigns VPI reaches (LRM 37.28),
// and what each answers. A value parameter, a localparam and a specparam are
// data objects of the scope declaring them, reached as a variable is; a type
// parameter names a type rather than holding a value, and a defparam and a
// param assign are what elaboration took a value or a type from.

#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/vpi_object.hpp"
#include "vpi_user.h"

namespace lyra::runtime {

class RuntimeEffects;

// Whether `object` is one of the objects this file answers for.
[[nodiscard]] auto IsParameterPart(const VpiObject& object) -> bool;

// The type parameters declared directly in `enclosing` of what `holder`
// declares, none for what is written in no block; and the one `identifier`
// names there, none where none is so named.
[[nodiscard]] auto TypeParametersDeclaredIn(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing)
    -> std::vector<VpiObject>;
[[nodiscard]] auto TypeParameterNamed(
    const ScopeHolder& holder, const abi::LexicalScopeRecord* enclosing,
    std::string_view identifier) -> std::optional<VpiObject>;

// The defparams `scope` declares, and the parameters the instantiation
// `instance` that `scope` declares assigns (LRM 37.11, 37.28).
[[nodiscard]] auto DefParamsOf(Scope& scope) -> std::vector<VpiObject>;
[[nodiscard]] auto ParamAssignsOf(
    Scope& scope, const abi::ElaboratedScopeRecord& instance)
    -> std::vector<VpiObject>;

// The type of `object` (LRM 37.3.1).
[[nodiscard]] auto TypeOfParameterPart(const VpiObject& object) -> PLI_INT32;

// The one object of type `relation` related to `from`, none where nothing is.
[[nodiscard]] auto OneRelatedToParameterPart(
    RuntimeEffects& run, PLI_INT32 relation, const VpiObject& from)
    -> VpiAnswer<std::optional<VpiObject>>;

// An integer property and a string property of `of`.
[[nodiscard]] auto ParameterPartIntegerProperty(
    PLI_INT32 property, const VpiObject& of) -> VpiAnswer<PLI_INT64>;
[[nodiscard]] auto ParameterPartStringProperty(
    PLI_INT32 property, const VpiObject& of)
    -> VpiAnswer<std::optional<std::string>>;

}  // namespace lyra::runtime
