#pragma once

#include <cstddef>
#include <type_traits>

#include "lyra/abi/records.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/value/container_core.hpp"
#include "lyra/value/container_lease.hpp"
#include "lyra/value/enumeration.hpp"

namespace lyra::abi {

// Hands `visit` each structure of the library a unit states constants of or
// reaches the members of, as the C++ type the library declares and the library
// declaration a type naming it names. It is the record part of those
// declarations: a layer stating a constant of one, or reaching a member of one,
// reads its members' types and places off the structure handed here, so the
// two sides read one declaration.
template <typename Visit>
constexpr void ForEachLibraryRecord(const Visit& visit) {
  using Decl = support::LibraryDecl;
  visit.template operator()<ObjectDefinition>(Decl::kObjectDefinition);
  visit.template operator()<ScopeInfo>(Decl::kScopeInfo);
  visit.template operator()<DefinitionRecord>(Decl::kDefinitionRecord);
  visit.template operator()<ElaboratedScopeRecord>(
      Decl::kElaboratedScopeRecord);
  visit.template operator()<LexicalScopeRecord>(Decl::kLexicalScopeRecord);
  visit.template operator()<ScopeDeclarations>(Decl::kScopeDeclarations);
  visit.template operator()<ScopeCallable>(Decl::kScopeCallable);
  visit.template operator()<LocationOp>(Decl::kLocationOp);
  visit.template operator()<Location>(Decl::kLocation);
  visit.template operator()<Position>(Decl::kPosition);
  visit.template operator()<StaticPrefix>(Decl::kStaticPrefix);
  visit.template operator()<WrittenPart>(Decl::kWrittenPart);
  visit.template operator()<CallSite>(Decl::kCallSite);
  visit.template operator()<Trampoline>(Decl::kTrampoline);
  visit.template operator()<Refusal>(Decl::kRefusal);
  visit.template operator()<AccessSummary>(Decl::kAccessSummary);
  visit.template operator()<ProcedureDescription>(Decl::kProcedureDescription);
  visit.template operator()<ProcessDefinition>(Decl::kProcessDefinition);
  visit.template operator()<ReactionDefinition>(Decl::kReactionDefinition);
  visit.template operator()<JoinedProcess>(Decl::kJoinedProcess);
  visit.template operator()<ClassObjectInfo>(Decl::kClassObjectInfo);
  visit.template operator()<InterfaceRow>(Decl::kInterfaceRow);
  visit.template operator()<ResolvedDefinition>(Decl::kResolvedDefinition);
  visit.template operator()<ResolvedMethod>(Decl::kResolvedMethod);
  visit.template operator()<ResolvedStatic>(Decl::kResolvedStatic);
  visit.template operator()<RunTimeClass>(Decl::kRunTimeClass);
  visit.template operator()<RunTimeClassReference>(
      Decl::kRunTimeClassReference);
  visit.template operator()<RunTimeClassPattern>(Decl::kRunTimeClassPattern);
  visit.template operator()<ConstructionTable>(Decl::kConstructionTable);
  visit.template operator()<Instantiation>(Decl::kInstantiation);
  visit.template operator()<GeneratePlaces>(Decl::kGeneratePlaces);
  visit.template operator()<Typespec>(Decl::kTypespec);
  visit.template operator()<TypespecMember>(Decl::kTypespecMember);
  visit.template operator()<StorageLocation>(Decl::kStorageLocation);
  visit.template operator()<DataObjectOperations>(Decl::kDataObjectOperations);
  visit.template operator()<DataObjectRecord>(Decl::kDataObjectRecord);
  visit.template operator()<DescribedPort>(Decl::kDescribedPort);
  visit.template operator()<TypeParameterRecord>(Decl::kTypeParameterRecord);
  visit.template operator()<DefParamRecord>(Decl::kDefParamRecord);
  visit.template operator()<ParamAssignRecord>(Decl::kParamAssignRecord);
  visit.template operator()<base::SourceLocation::Impl>(
      Decl::kSourceLocationRecord);
  visit.template operator()<value::Enumeration>(Decl::kEnumeration);
  visit.template operator()<value::DynamicArrayCore>(Decl::kDynamicArray);
  visit.template operator()<value::QueueCore>(Decl::kQueue);
  visit.template operator()<value::AssociativeArrayCore>(
      Decl::kAssociativeArray);
  visit.template operator()<value::Recycler>(Decl::kRecycler);
  visit.template operator()<value::QueueBounds>(Decl::kQueueBounds);
  visit.template operator()<value::LeaseCount>(Decl::kLeaseCount);
}

// Where `Record` is listed above: the declaration naming it, and how many times
// it is listed, which is once for every structure a constant is stated as.
struct LibraryRecordListing {
  support::LibraryDecl decl{};
  std::size_t times = 0;
};

template <typename Record>
consteval auto ListingOf() -> LibraryRecordListing {
  LibraryRecordListing listing;
  ForEachLibraryRecord([&]<typename Listed>(support::LibraryDecl decl) {
    if constexpr (std::is_same_v<Listed, Record>) {
      listing = {.decl = decl, .times = listing.times + 1};
    }
  });
  return listing;
}

// The library declaration naming the library's structure `Record`.
template <typename Record>
consteval auto LibraryDeclOf() -> support::LibraryDecl {
  static_assert(
      ListingOf<Record>().times == 1,
      "a structure of the library is listed other than once among those a "
      "constant is stated as");
  return ListingOf<Record>().decl;
}

}  // namespace lyra::abi
