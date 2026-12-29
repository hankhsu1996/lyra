#pragma once

#include <algorithm>
#include <cstddef>
#include <memory>
#include <optional>
#include <string_view>
#include <type_traits>
#include <variant>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/any.hpp"
#include "lyra/runtime/assertion_control.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/delay.hpp"
#include "lyra/runtime/evaluation_table.hpp"
#include "lyra/runtime/event_order.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/foreign_execution.hpp"
#include "lyra/runtime/fork.hpp"
#include "lyra/runtime/hierarchy_segment.hpp"
#include "lyra/runtime/loop_blocks.hpp"
#include "lyra/runtime/mem_file.hpp"
#include "lyra/runtime/named_region.hpp"
#include "lyra/runtime/net.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/open_write.hpp"
#include "lyra/runtime/process_control.hpp"
#include "lyra/runtime/property_wait.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/sampled_histories.hpp"
#include "lyra/runtime/shared_pointer.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/value_change_wait.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/weak_reference.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/movability.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/value/any.hpp"
#include "lyra/value/any_value.hpp"
#include "lyra/value/bit_vec.hpp"
#include "lyra/value/byte_string.hpp"
#include "lyra/value/container_class.hpp"
#include "lyra/value/container_core.hpp"
#include "lyra/value/dpi_open_array.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral_fwd.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/string.hpp"
#include "svdpi.h"

namespace lyra::runtime {

// Whether an object of `T` fits the storage `stated` for it, as the compiler
// building this lays `T` out. MIR counts what a frame keeps by the storage
// stated, and on the C++ backend the host compiler lays out every class and
// every frame, so a class it lays out larger than stated would make a frame
// keep more than MIR counted; this header is compiled with every emitted unit,
// so such a host is refused where it compiles the program.
template <typename T>
constexpr auto FitsStatedStorage(const support::ObjectLayout& stated) -> bool {
  return sizeof(T) <= stated.layout.size && alignof(T) <= stated.layout.align &&
         (stated.needs_end || std::is_trivially_destructible_v<T>);
}

// The least storage every one of `T...` fits: as large and as aligned as the
// largest and the most aligned of them, and ended where any of them has
// anything to end.
template <typename... T>
constexpr auto StorageEnclosing() -> support::ObjectLayout {
  return support::ObjectLayout{
      .layout =
          {.size = std::max({sizeof(T)...}),
           .align = std::max({alignof(T)...})},
      .needs_end = (!std::is_trivially_destructible_v<T> || ...)};
}

// The classes built in one storage a declaration or the IR states: `Built`,
// which the library's own entries build there and the execution backend calls
// them to, and `Written`, the class the C++ backend's code uses there. They
// are one class but where the C++ backend names a class template over the
// type's arguments -- named here over a string, since such a class holds its
// elements elsewhere and is laid out alike whatever they are -- or the
// library's container class for the same value.
template <typename Built, typename Written = Built>
struct BuiltIn {};

// The implementation a container class is laid out over here, declared by
// none: the class's layout is its core's whatever its implementation is.
struct NoImpl;

// Hands `visit` each declaration of the library's whose object is laid out as
// a class: by value where a holder gives the object storage of its own, which
// the declaration states, and otherwise as a member of an object holding it
// whole. Every check of the storage a declaration states, and every layout
// read off the class a declaration stands for, reads this pairing.
template <typename Visit>
constexpr void ForEachDeclaredObjectClass(const Visit& visit) {
  using support::LibraryDecl;
  visit(LibraryDecl::kTrigger, BuiltIn<Trigger>{});
  visit(LibraryDecl::kObservation, BuiltIn<Observation>{});
  visit(LibraryDecl::kAccessReport, BuiltIn<AccessReport>{});
  visit(LibraryDecl::kDelayWait, BuiltIn<DelayAwaiter>{});
  visit(LibraryDecl::kNamedRegionWait, BuiltIn<NamedRegionAwaiter>{});
  visit(LibraryDecl::kJoinWait, BuiltIn<JoinAwaiter>{});
  visit(LibraryDecl::kWaitForkWait, BuiltIn<WaitForkAwaiter>{});
  visit(LibraryDecl::kStandingWait, BuiltIn<StandingAwaiter>{});
  visit(
      LibraryDecl::kStandingConditionWait, BuiltIn<StandingConditionAwaiter>{});
  visit(LibraryDecl::kPerIntervalWait, BuiltIn<PerIntervalAwaiter>{});
  visit(LibraryDecl::kContinuousWait, BuiltIn<ContinuousAwaiter>{});
  visit(
      LibraryDecl::kRecollectingEventWait, BuiltIn<RecollectingEventAwaiter>{});
  visit(
      LibraryDecl::kRecollectingConditionWait,
      BuiltIn<RecollectingConditionAwaiter>{});
  visit(LibraryDecl::kEventOrderWait, BuiltIn<EventOrderAwaiter>{});
  visit(
      LibraryDecl::kProcessTerminationWait,
      BuiltIn<ProcessTerminationAwaiter>{});
  visit(LibraryDecl::kForeignTaskCallWait, BuiltIn<ForeignTaskCallAwaiter>{});
  visit(
      LibraryDecl::kPropertyEvaluationWait,
      BuiltIn<PropertyEvaluationAwaiter>{});
  visit(LibraryDecl::kLeasedReference, BuiltIn<LeasedReference>{});
  visit(LibraryDecl::kHierarchySegment, BuiltIn<HierarchySegment>{});
  visit(LibraryDecl::kChannelCancellation, BuiltIn<ChannelCancellation>{});
  visit(LibraryDecl::kNoThreadContext, BuiltIn<NoThreadContext>{});
  visit(LibraryDecl::kWeakReference, BuiltIn<WeakObjectRef>{});
  visit(LibraryDecl::kString, BuiltIn<value::String>{});
  visit(
      LibraryDecl::kDynamicArray,
      BuiltIn<
          value::DynamicArrayCore,
          value::Container<value::DynamicArrayCore, NoImpl>>{});
  visit(
      LibraryDecl::kQueue,
      BuiltIn<value::QueueCore, value::Container<value::QueueCore, NoImpl>>{});
  visit(
      LibraryDecl::kAssociativeArray,
      BuiltIn<
          value::AssociativeArrayCore,
          value::Container<value::AssociativeArrayCore, NoImpl>>{});
  visit(LibraryDecl::kWildcardIndex, BuiltIn<value::AnyValue>{});
  visit(LibraryDecl::kAny, BuiltIn<value::Any>{});
  visit(LibraryDecl::kBitVec, BuiltIn<value::BitVec>{});
  visit(LibraryDecl::kStringView, BuiltIn<std::string_view>{});
  visit(LibraryDecl::kPrintItem, BuiltIn<value::PrintItem>{});
  visit(LibraryDecl::kFormatSpec, BuiltIn<value::FormatSpec>{});
  visit(LibraryDecl::kFormatArg, BuiltIn<value::FormatArg>{});
  visit(LibraryDecl::kByteString, BuiltIn<value::ByteString>{});
  visit(
      LibraryDecl::kDpiOpenArray,
      BuiltIn<value::DpiOpenArray, value::DpiOpenArrayOf<svBitVecVal>>{});
  visit(LibraryDecl::kDpiBitChunk, BuiltIn<svBitVecVal>{});
  visit(LibraryDecl::kDpiLogicChunk, BuiltIn<svLogicVecVal>{});
  visit(LibraryDecl::kMemoryWords, BuiltIn<MemoryWords>{});
  visit(
      LibraryDecl::kSourceLocationScope, BuiltIn<base::SourceLocationScope>{});
  visit(LibraryDecl::kCancellableCall, BuiltIn<CancellableCall>{});
  visit(LibraryDecl::kCancellationTarget, BuiltIn<CancellationTarget>{});
  visit(LibraryDecl::kCancellableBody, BuiltIn<CancellableBody>{});
  visit(LibraryDecl::kCancellableActivation, BuiltIn<CancellableActivation>{});
  visit(LibraryDecl::kTimer, BuiltIn<Timer>{});
  visit(LibraryDecl::kSampledHistories, BuiltIn<SampledHistories>{});
  visit(LibraryDecl::kEvaluationTable, BuiltIn<EvaluationTable>{});
  visit(LibraryDecl::kAssertionControl, BuiltIn<AssertionControl>{});
  visit(LibraryDecl::kLoopBlocks, BuiltIn<LoopBlocks>{});
  visit(
      LibraryDecl::kPartNetDriver,
      BuiltIn<AttachedPositionsDriver, PartNetDriver<value::LogicVector<8>>>{});
  visit(
      LibraryDecl::kWholeNetDriver,
      BuiltIn<AttachedWholeDriver, WholeNetDriver<value::LogicVector<8>>>{});
  visit(
      LibraryDecl::kThreeStateNetDriver,
      BuiltIn<
          AttachedPositionsDriver,
          ThreeStateNetDriver<value::LogicVector<8>>>{});
  visit(
      LibraryDecl::kUnresolvedNetDriver,
      BuiltIn<UnresolvedNetDriver<value::String>>{});
  visit(
      LibraryDecl::kVariableReference,
      BuiltIn<ErasedReference, VariableRef<value::String>>{});
  visit(
      LibraryDecl::kReferenceWrapper,
      BuiltIn<ErasedReference, VariableRef<value::String>>{});
  visit(
      LibraryDecl::kDrivenVariable,
      BuiltIn<ErasedReference, VariableRef<value::String>>{});
  visit(LibraryDecl::kAnyReference, BuiltIn<AnyReference>{});
  visit(LibraryDecl::kOpenWrite, BuiltIn<OpenWrite>{});
  visit(LibraryDecl::kDesignation, BuiltIn<ErasedDesignation>{});
  visit(
      LibraryDecl::kObjectWrite,
      BuiltIn<ErasedObjectWrite, ObjectWrite<GcObject>>{});
}

// The same for each object of a type the IR owns that a holder gives storage
// of its own, with the object whose storage is stated for it.
template <typename Visit>
constexpr void ForEachStatedObjectClass(const Visit& visit) {
  using support::LibraryObject;
  visit(LibraryObject::kPromise, BuiltIn<Coroutine<void>::promise_type>{});
  visit(
      LibraryObject::kSharedPointer,
      BuiltIn<SharedPointer, std::shared_ptr<value::String>>{});
  visit(support::ValueDomain::kManagedRef, BuiltIn<value::ObjectRef>{});
}

// Every declaration laid out as a class -- one held by value, or as a member
// of an object holding it whole -- is paired with its classes exactly once,
// and no other is, so a declaration added without its classes fails to
// compile here rather than going unchecked against the storage it states.
// Storage over values is laid out for the domain of the values it holds, so
// it is no one class.
consteval auto EveryClassIsPairedOnce() -> bool {
  bool paired_once = true;
  support::ForEachLibraryDecl([&](support::LibraryDecl decl) {
    std::size_t times = 0;
    ForEachDeclaredObjectClass([&](support::LibraryDecl paired, auto) {
      if (paired == decl) {
        ++times;
      }
    });
    const support::LibraryDeclData& declaration = support::DeclarationOf(decl);
    const bool laid_out_as_a_class =
        !std::holds_alternative<support::StorageElsewhere>(
            declaration.holding) &&
        !support::IsStorageOverValues(decl);
    paired_once = paired_once && times == (laid_out_as_a_class ? 1U : 0U);
  });
  return paired_once;
}
static_assert(
    EveryClassIsPairedOnce(),
    "a declaration of the library's laid out as a class is paired with its "
    "classes other than once, or one laid out otherwise is paired with some");

consteval auto EveryClassFitsItsStatedStorage() -> bool {
  bool fits = true;
  ForEachDeclaredObjectClass([&]<typename Built, typename Written>(
                                 support::LibraryDecl decl,
                                 BuiltIn<Built, Written>) {
    const std::optional<support::ObjectLayout> stated =
        support::ObjectStorageOf(decl);
    fits =
        fits && (!stated.has_value() || (FitsStatedStorage<Built>(*stated) &&
                                         FitsStatedStorage<Written>(*stated)));
  });
  ForEachStatedObjectClass([&]<typename Built, typename Written>(
                               const support::RuntimeObject& object,
                               BuiltIn<Built, Written>) {
    const std::optional<support::ObjectLayout> stated =
        support::StatedStorageOf(object);
    fits = fits && stated.has_value() && FitsStatedStorage<Built>(*stated) &&
           FitsStatedStorage<Written>(*stated);
  });
  return fits;
}
static_assert(
    EveryClassFitsItsStatedStorage(),
    "a class a backend builds is larger, more aligned or harder to end than "
    "the storage stated for it");

// Whether a value of `T` leaves where it lies as its declaration says one
// does: by a copy, by a move alone, or not at all.
template <typename T>
constexpr auto CopiesAsStated(support::Movability stated) -> bool {
  switch (stated) {
    case support::Movability::kCopyable:
      return std::is_copy_constructible_v<T>;
    case support::Movability::kMovable:
      return !std::is_copy_constructible_v<T> &&
             std::is_move_constructible_v<T>;
    case support::Movability::kImmovable:
      return !std::is_copy_constructible_v<T> &&
             !std::is_move_constructible_v<T>;
  }
  return false;
}

consteval auto EveryClassCopiesAsStated() -> bool {
  bool copies = true;
  ForEachDeclaredObjectClass([&]<typename Built, typename Written>(
                                 support::LibraryDecl decl,
                                 BuiltIn<Built, Written>) {
    const support::Movability stated = support::DeclarationOf(decl).movability;
    copies = copies && CopiesAsStated<Built>(stated) &&
             CopiesAsStated<Written>(stated);
  });
  return copies;
}
static_assert(
    EveryClassCopiesAsStated(),
    "a class a backend builds is copied or moved otherwise than its "
    "declaration states");

// A body copies an object stated to have nothing to end as its bytes, which
// copies the object only where its class does no more than that. C++ lets a
// class with nothing to end do more, so each class is asked.
consteval auto EveryClassWithNothingToEndIsItsBytes() -> bool {
  bool its_bytes = true;
  ForEachDeclaredObjectClass(
      [&]<typename Built, typename Written>(
          support::LibraryDecl decl, BuiltIn<Built, Written>) {
        const std::optional<support::ObjectLayout> stated =
            support::ObjectStorageOf(decl);
        its_bytes = its_bytes && (!stated.has_value() || stated->needs_end ||
                                  (std::is_trivially_copyable_v<Built> &&
                                   std::is_trivially_copyable_v<Written>));
      });
  return its_bytes;
}
static_assert(
    EveryClassWithNothingToEndIsItsBytes(),
    "a class stated to have nothing to end does more than copy its bytes "
    "where it is copied");

}  // namespace lyra::runtime
