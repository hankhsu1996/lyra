#include "lyra/value/library_value_types.hpp"

#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/value/any.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/bit_vec.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/unmanaged_ref.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_witnesses_of.hpp"

namespace lyra::value {

void LacksOperation() {
  throw InternalError(
      "value type: an operation is asked of a type the language does not "
      "define it for -- please report this as a bug");
}

void StreamNotYetSupported() {
  throw SimulationError::LimitOfTheTool(
      "reading this value as a stream of bits, or building one from it, is "
      "not yet supported with '--backend llvm'");
}

extern "C" {
constinit const ValueType lyra_rt_wildcard_index_value_type =
    LibraryValueType<AnyValue>();
constinit const ValueType lyra_rt_any_value_type = LibraryValueType<Any>();
constinit const ValueType lyra_rt_string_value_type =
    LibraryValueType<String>();
constinit const ValueType lyra_rt_bitvec_value_type =
    LibraryValueType<BitVec>();
constinit const ValueType lyra_rt_real_value_type = LibraryValueType<Real>();
constinit const ValueType lyra_rt_shortreal_value_type =
    LibraryValueType<ShortReal>();
constinit const ValueType lyra_rt_unmanagedref_value_type =
    LibraryValueType<UnmanagedRef>();
constinit const ValueType lyra_rt_managedref_value_type =
    LibraryValueType<ObjectRef>();

constinit const OperationFunctions lyra_rt_string_operation_functions =
    kOperationFunctionsFor<OperationsOf<String>>;
constinit const OperationFunctions lyra_rt_real_operation_functions =
    kOperationFunctionsFor<OperationsOf<Real>>;
constinit const OperationFunctions lyra_rt_shortreal_operation_functions =
    kOperationFunctionsFor<OperationsOf<ShortReal>>;
constinit const OperationFunctions lyra_rt_unmanagedref_operation_functions =
    kOperationFunctionsFor<OperationsOf<UnmanagedRef>>;
constinit const OperationFunctions lyra_rt_managedref_operation_functions =
    kOperationFunctionsFor<OperationsOf<ObjectRef>>;

constinit const ValueOperations lyra_rt_string_value_operations{
    .functions = &lyra_rt_string_operation_functions,
    .type = &lyra_rt_string_value_type,
    .element = nullptr};
constinit const ValueOperations lyra_rt_real_value_operations{
    .functions = &lyra_rt_real_operation_functions,
    .type = &lyra_rt_real_value_type,
    .element = nullptr};
constinit const ValueOperations lyra_rt_shortreal_value_operations{
    .functions = &lyra_rt_shortreal_operation_functions,
    .type = &lyra_rt_shortreal_value_type,
    .element = nullptr};
constinit const ValueOperations lyra_rt_unmanagedref_value_operations{
    .functions = &lyra_rt_unmanagedref_operation_functions,
    .type = &lyra_rt_unmanagedref_value_type,
    .element = nullptr};
constinit const ValueOperations lyra_rt_managedref_value_operations{
    .functions = &lyra_rt_managedref_operation_functions,
    .type = &lyra_rt_managedref_value_type,
    .element = nullptr};
}

}  // namespace lyra::value
