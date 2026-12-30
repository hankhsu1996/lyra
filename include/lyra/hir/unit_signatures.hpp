#pragma once

#include <algorithm>
#include <cstddef>
#include <format>
#include <span>
#include <string>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/namespace_values.hpp"
#include "lyra/hir/signature_reads.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// What every unit in the design publishes, and the values each namespace
// holds: filled by the declaration phase and read by the body phase. Holding
// them in one place is what makes the set of facts that crossed enumerable,
// rather than whatever the frontend's whole-design graph happened to reach.
//
// What published something is found by name, which is the identity a reference
// carries across the boundary: a unit's, or a specialization's where several
// are one unit. A namespace's values are found by the name of its one lowering;
// there is no shared table of ids to match on.
//
// Only the reader below reads it, and a reader records every read in the
// record of the lowering it serves, so what a lowering depends on is what it
// took, recorded as it took it, as rustc records an edge where a query reads.
// The record is taken at the read because a read can decide what a construct
// means and leave nothing of the unit it read in what is written.
class UnitSignatures {
 public:
  // Whether a lowering of the unit named `unit_name` that built the generate
  // blocks of the classes `block_classes` adds to what the unit publishes: it
  // is the unit's first, or built a block of a class none before it did. A
  // unit publishes what each of its lowerings does alike, and the class of
  // every generate block any of them built (LRM 27) with what is declared in
  // it, so a lowering adding nothing need not be declared to state the unit.
  [[nodiscard]] auto AddsTo(
      const std::string& unit_name,
      std::span<const support::DefPath> block_classes) const -> bool {
    const UnitSignature* held = Find(unit_name);
    if (held == nullptr) return true;
    const auto* element = std::get_if<PublishedDesignElement>(&held->unit);
    return element != nullptr &&
           std::ranges::any_of(
               block_classes, [&](const support::DefPath& class_path) {
                 return element->FindScopeClass(class_path) == nullptr;
               });
  }

  // Records what a lowering adding to its unit publishes, under the unit's
  // name, as soon as it is declared, so what is held is one signature per unit
  // whatever the number of its lowerings. The first lowering of a unit
  // publishes for it, and each later one adds the blocks it built that none
  // before it did. A specialization publishes under its own name, the types it
  // is of being its alone.
  void RecordSignature(UnitSignature published) {
    const auto held = by_name_.find(PublisherOf(published));
    if (held == by_name_.end()) {
      std::string name = PublisherOf(published);
      by_name_.emplace(std::move(name), std::move(published));
    } else {
      PublishBlocksBuiltBy(held->second, published);
    }
  }

  // Holds what one lowering of a unit declares to what the unit publishes,
  // once every unit is stated, and throws where the two differ. The first
  // lowering of every unit published for it, so an absent unit is a compiler
  // bug.
  void VerifyPublishedAlike(const UnitSignature& declared) const {
    const UnitSignature* unit = Find(PublisherOf(declared));
    if (unit == nullptr) {
      throw InternalError(
          std::format(
              "UnitSignatures::VerifyPublishedAlike: unit '{}' was never "
              "stated, and one of its lowerings is being lowered",
              PublisherOf(declared)));
    }
    VerifyPublishesAsItsUnit(*unit, declared);
  }

  // Puts what each unit publishes in path order, once every lowering of the
  // design has published and before anything reads it, so which lowering the
  // design happened to list first does not show in what the unit publishes.
  void PutInPathOrder() {
    for (auto& [_, signature] : by_name_) {
      signature = InPathOrder(std::move(signature));
    }
  }

  // Records the values the namespace lowered as `lowering` holds.
  void RecordValues(std::string lowering, NamespaceValues values) {
    if (!values_.emplace(std::move(lowering), std::move(values)).second) {
      throw InternalError(
          "UnitSignatures::RecordValues: one lowering publishes its values "
          "once");
    }
  }

  // How many signatures and how many namespaces' values are held, for the
  // run's statistics: one of each per unit, whatever the number of instances.
  [[nodiscard]] auto SignatureCount() const -> std::size_t {
    return by_name_.size();
  }
  [[nodiscard]] auto ValuesCount() const -> std::size_t {
    return values_.size();
  }

 private:
  friend class SignatureReader;

  // What is published under `publisher`, or nullptr when the design compiles
  // nothing of that name. An absent answer means there is nothing to compile
  // against, which is the same answer a name the unit never published gets.
  [[nodiscard]] auto Find(const std::string& publisher) const
      -> const UnitSignature* {
    const auto it = by_name_.find(publisher);
    return it == by_name_.end() ? nullptr : &it->second;
  }

  // What the unit an instance is built from publishes. Every instance the
  // design holds belongs to a scope the design compiles, and compiling a scope
  // compiles the units it instantiates, so an instantiated name is always here
  // and the absence is a compiler bug rather than a case a caller handles.
  [[nodiscard]] auto Instantiated(const std::string& unit_name) const
      -> const UnitSignature& {
    const UnitSignature* signature = Find(unit_name);
    if (signature == nullptr) {
      throw InternalError(
          std::format(
              "UnitSignatures::Instantiated: no signature for the instantiated "
              "unit '{}'; the design compiles every unit it instantiates",
              unit_name));
    }
    return *signature;
  }

  // What the unit declaring `declaration` publishes. A unit names a declared
  // type only of a unit the design compiles, so the absence is a compiler bug.
  [[nodiscard]] auto Declaring(const TypeDeclarationRef& declaration) const
      -> const UnitSignature& {
    const UnitSignature* signature = Find(PublisherOf(declaration));
    if (signature == nullptr) {
      throw InternalError(
          std::format(
              "UnitSignatures::Declaring: no signature of '{}', which declares "
              "'{}'; the design compiles every unit a type names",
              PublisherOf(declaration), support::DisplayOf(declaration.path)));
    }
    return *signature;
  }

  // The units of the design that hold a namespace's storage, in name order. A
  // namespace is a unit that roots no object (LRM 26.2), and a signature says
  // which it is, so the one artifact that has to bring every namespace up reads
  // the set off the signatures it already reads. A unit of specializations
  // holds none, each keeping its own in its run-time class. Sorted because the
  // set is walked to emit calls, and a design compiles to the same program each
  // time.
  [[nodiscard]] auto NamespaceUnitNames() const -> std::vector<std::string> {
    std::vector<std::string> names;
    for (const auto& [name, signature] : by_name_) {
      if (std::holds_alternative<NamespaceDeclaration>(signature.unit) &&
          std::holds_alternative<std::monostate>(signature.specialization)) {
        names.push_back(name);
      }
    }
    std::ranges::sort(names);
    return names;
  }

  // The values the namespace lowered as `lowering` holds. Every namespace of
  // the design publishes, and only a namespace's parameter is read by value,
  // so an absent one is a compiler bug.
  [[nodiscard]] auto ValuesOf(const std::string& lowering) const
      -> const NamespaceValues& {
    const auto it = values_.find(lowering);
    if (it == values_.end()) {
      throw InternalError(
          std::format(
              "UnitSignatures::ValuesOf: namespace '{}' published no "
              "values; every namespace of the design publishes",
              lowering));
    }
    return it->second;
  }

  std::unordered_map<std::string, UnitSignature> by_name_;
  std::unordered_map<std::string, NamespaceValues> values_;
};

// The one way a lowering reads what the design's units publish. Each answer is
// recorded in `reads` as it is given, whatever the lowering then makes of it,
// and a read of the reading unit's own signature records nothing, since a unit
// depends on its own text anyway. Recording changes nothing the lowering
// computes, so it is done through a reader the lowering holds as const.
class SignatureReader {
 public:
  SignatureReader(
      const UnitSignatures& signatures, std::string reading_unit,
      SignatureReads& reads)
      : SignatureReader(signatures, std::move(reading_unit), &reads) {
  }

  // A reader whose reads nothing records, for a computation made from the
  // whole design and so computed again on every build whatever it read, as
  // rustc names a region that reads without recording.
  [[nodiscard]] static auto Untracked(
      const UnitSignatures& signatures, std::string reading_unit)
      -> SignatureReader {
    return {signatures, std::move(reading_unit), nullptr};
  }

  [[nodiscard]] auto Find(const std::string& publisher) const
      -> const UnitSignature* {
    ReadSignatureOf(publisher);
    return signatures_->Find(publisher);
  }

  [[nodiscard]] auto Instantiated(const std::string& unit_name) const
      -> const UnitSignature& {
    ReadSignatureOf(unit_name);
    return signatures_->Instantiated(unit_name);
  }

  [[nodiscard]] auto Declaring(const TypeDeclarationRef& declaration) const
      -> const UnitSignature& {
    ReadSignatureOf(PublisherOf(declaration));
    return signatures_->Declaring(declaration);
  }

  [[nodiscard]] auto NamespaceUnitNames() const -> std::vector<std::string> {
    Record(UnitListRead{});
    return signatures_->NamespaceUnitNames();
  }

  [[nodiscard]] auto ValuesOf(const std::string& lowering) const
      -> const NamespaceValues& {
    Record(ValuesRead{.lowering = lowering});
    return signatures_->ValuesOf(lowering);
  }

 private:
  SignatureReader(
      const UnitSignatures& signatures, std::string reading_unit,
      SignatureReads* reads)
      : signatures_(&signatures),
        reading_unit_(std::move(reading_unit)),
        reads_(reads) {
  }

  void ReadSignatureOf(const std::string& publisher) const {
    if (publisher != reading_unit_) {
      Record(UnitSignatureRead{.unit_name = publisher});
    }
  }

  void Record(ReadOfAnotherUnit read) const {
    if (reads_ != nullptr) reads_->insert(std::move(read));
  }

  const UnitSignatures* signatures_;
  std::string reading_unit_;
  // Where reads are recorded, or nothing for an untracked reader.
  SignatureReads* reads_;
};

}  // namespace lyra::hir
