#include "lyra/lowering/ast_to_hir/unit_grouping.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/structure_bytes.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
#include "lyra/lowering/ast_to_hir/elaborated_instances.hpp"
#include "lyra/lowering/ast_to_hir/library_cell.hpp"
#include "lyra/lowering/ast_to_hir/outside_reach.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// A digest as text.
auto Hex(std::uint64_t digest) -> std::string {
  return std::format("{:016x}", digest);
}

// The instance holding the scope `symbol` stands in, or nothing where it stands
// in none: a top's own parent is the design's root.
auto Enclosing(const slang::ast::Symbol& symbol)
    -> const slang::ast::InstanceSymbol* {
  const slang::ast::Scope* parent = symbol.getParentScope();
  const slang::ast::InstanceBodySymbol* body =
      parent != nullptr ? parent->getContainingInstance() : nullptr;
  return body != nullptr ? body->parentInstance : nullptr;
}

// Whether `inst` is `root` or stands somewhere inside it.
auto Inside(
    const slang::ast::InstanceSymbol& inst,
    const slang::ast::InstanceSymbol& root) -> bool {
  for (const slang::ast::InstanceSymbol* at = &inst; at != nullptr;
       at = Enclosing(*at)) {
    if (at == &root) return true;
  }
  return false;
}

// The instances declaring a type `type` names, by its declaration or through
// the elements it holds.
void InstancesDeclaring(
    const slang::ast::Type& type,
    std::vector<const slang::ast::InstanceSymbol*>& out) {
  const slang::ast::Type& canonical = type.getCanonicalType();
  // A type the source declares is one type per declaration (LRM 6.22.1, 8.3),
  // so it names the instance declaring it.
  if (canonical.isClass() || canonical.isCovergroup() || canonical.isEnum() ||
      canonical.isStruct() || canonical.isPackedUnion() ||
      canonical.isUnpackedUnion()) {
    const slang::ast::Symbol& home = UnitHomeOf(canonical);
    if (const auto* body = home.as_if<slang::ast::InstanceBodySymbol>()) {
      out.push_back(&InstantiationOf(*body));
    }
    return;
  }
  if (canonical.isVirtualInterface()) {
    out.push_back(&canonical.as<slang::ast::VirtualInterfaceType>().iface);
    return;
  }
  if (canonical.isAssociativeArray()) {
    const auto& assoc = canonical.as<slang::ast::AssociativeArrayType>();
    if (assoc.indexType != nullptr) InstancesDeclaring(*assoc.indexType, out);
    InstancesDeclaring(assoc.elementType, out);
    return;
  }
  if (const slang::ast::Type* element = canonical.getArrayElementType()) {
    InstancesDeclaring(*element, out);
  }
}

class Grouping;

// The naming one lowering is described in while units are found: the
// instance being described and every other instance of its lowering by one
// mark, one outside it that its text reaches by where it stands among those,
// and any other by its unit; and an interface a type names by all the type
// names of it, which holds whichever of these the virtual interface instance
// made for the type is. What a lowering publishes names no instance it holds.
class GroupingNames final : public InstanceNames {
 public:
  GroupingNames(
      Grouping& grouping, const slang::ast::InstanceSymbol& described,
      const std::vector<const slang::ast::InstanceSymbol*>& reached,
      std::set<std::size_t>& named)
      : grouping_(&grouping),
        described_(&described),
        reached_(&reached),
        named_(&named) {
  }

  [[nodiscard]] auto NameOf(const slang::ast::InstanceSymbol& inst) const
      -> std::string override;

  [[nodiscard]] auto InterfaceNameOf(
      const slang::ast::InstanceSymbol& iface) const -> std::string override {
    return "i:" + InterfaceIdentity(iface, *this);
  }

  [[nodiscard]] auto BlockStepOf(const slang::ast::GenerateBlockSymbol& block)
      const -> support::GenerateBlockStep override;

 private:
  // An instance outside the one described: by where it stands among what that
  // one reaches, noting each place it holds there, or else by its unit. One
  // instance may hold two places where another instance of the same lowering
  // holds two instances, so every place it holds is named.
  [[nodiscard]] auto OutsideNameOf(const slang::ast::InstanceSymbol& inst) const
      -> std::string;

  Grouping* grouping_;
  const slang::ast::InstanceSymbol* described_;
  const std::vector<const slang::ast::InstanceSymbol*>* reached_;
  // Which of the reached instances what was declared names, by position, held
  // by the description this naming serves.
  std::set<std::size_t>* named_;
};

// Every distinct thing of one kind grouping wrote, each by its digest and held
// against the whole of what was written for it: two are alike exactly where
// everything written of them is equal, and two that differ but share a digest
// cannot be named apart, which is reported rather than taken for one. Each is
// written with what it names by digest, and each of those was held to its own
// text in turn, so a digest stands for one text all the way down.
class Interned {
 public:
  explicit Interned(std::string_view kind) : kind_(kind) {
  }

  auto Of(std::string written) -> std::uint64_t {
    const std::uint64_t digest = NameDigest(written);
    const auto [kept, fresh] = written_.try_emplace(digest, std::move(written));
    if (!fresh && kept->second != written) {
      throw InternalError(
          std::format(
              "Grouping: two {} that differ reached one digest, so the digest "
              "no longer tells them apart -- please report this as a bug",
              kind_));
    }
    return digest;
  }

 private:
  std::string_view kind_;
  std::unordered_map<std::uint64_t, std::string> written_;
};

// The body a lowering is lowered from, which is what one is identified by
// while units are found: an in-memory identity that never crosses a unit.
using Body = const slang::ast::InstanceBodySymbol*;

class Grouping {
 public:
  // A virtual interface instance is served by an instance of the design
  // wherever the design holds one elaborated alike: the type is the unit of the
  // instances it can hold (LRM 25.9), and the virtual interface instance has no
  // code bound, so it cannot say what an instance's code says of the unit,
  // such as which parameters an object is handed. An instance whose hierarchy
  // a defparam, a bind or a configuration changed is of the type's interface
  // and parameters but elaborated apart, so it is no such instance.
  Grouping(
      const ElaboratedInstances& instances, const GenerateConstructs& generates,
      std::span<const slang::ast::InstanceSymbol* const> lowered,
      std::span<const slang::ast::InstanceSymbol* const> virtual_instances,
      const DeclareLowering& declare)
      : instances_(&instances), generates_(&generates), declare_(&declare) {
    for (const slang::ast::InstanceSymbol* virtual_instance :
         virtual_instances) {
      const auto of_the_type =
          std::ranges::find_if(lowered, [&](const auto* inst) {
            return VirtualInterfaceInstanceOf(*inst) == nullptr &&
                   inst->body.hasSameType(virtual_instance->body) &&
                   ElaboratedAsDeclared(inst->body);
          });
      if (of_the_type != lowered.end()) {
        serving_instance_of_.emplace(virtual_instance, *of_the_type);
      }
    }
  }

  // What the lowering of `inst` publishes, every reference in it written by
  // what it reaches.
  auto StructureOf(const slang::ast::InstanceSymbol& inst) -> std::uint64_t {
    const Body body = &CanonicalBodyOf(inst);
    if (const auto kept = descriptions_.find(body);
        kept != descriptions_.end()) {
      return kept->second.structure;
    }
    const slang::ast::InstanceSymbol& described = InstantiationOf(*body);
    being_described_.push_back(body);
    const std::vector<const slang::ast::InstanceSymbol*> reached =
        ReachedFrom(described);
    std::set<std::size_t> named;
    const GroupingNames names(*this, described, reached, named);
    const std::string own_unit = names.NameOf(described);

    // A block's class, written by the digest of what it publishes.
    std::map<support::DefPath, std::uint64_t> blocks;
    // The block being written. A path inside it is written from it, and one
    // reaching a block around it by how far out that block stands, so where
    // the block stands says nothing of what it holds.
    const support::DefPath* writing = nullptr;
    const hir::ReferenceBytes reference =
        [&](const std::string& unit_name,
            const support::DefPath& path) -> std::string {
      if (unit_name != own_unit) {
        return unit_name + "|" + support::DefPathIdentity(path);
      }
      std::string out = "s|";
      support::DefPath prefix;
      std::size_t from = 0;
      if (writing != nullptr) {
        const auto apart = std::ranges::mismatch(writing->data, path.data);
        const auto common =
            static_cast<std::size_t>(apart.in1 - writing->data.begin());
        out += std::format("up{};", writing->data.size() - common);
        prefix.data.assign(path.data.begin(), apart.in2);
        from = common;
      }
      for (const support::DefPathData& step :
           std::span{path.data}.subspan(from)) {
        prefix.data.push_back(step);
        const auto block = blocks.find(prefix);
        if (std::holds_alternative<support::GenerateBlockStep>(step) &&
            block != blocks.end()) {
          out += std::format("b{};", Hex(block->second));
        } else {
          out += support::DefPathIdentity(support::DefPath{.data = {step}});
        }
      }
      return out;
    };
    // Each block is written as it is published, the blocks it holds before
    // it, so a block is held only until it is written, and one holding another
    // writes that one by its digest.
    const BlockClassConsumer write_block =
        [&](const hir::UnitSignature& published,
            const hir::ScopeClassSignature& block) {
          writing = &block.class_path;
          std::string written =
              hir::BlockClassBytes(published, block, reference);
          writing = nullptr;
          blocks.insert_or_assign(
              block.class_path, blocks_found_.Of(std::move(written)));
        };
    const std::optional<hir::UnitSignature> declared =
        (*declare_)(described, names, write_block);
    // One that fails to declare stops the compile once grouping returns, and
    // is a unit of its own until then.
    if (!declared.has_value()) {
      being_described_.pop_back();
      return descriptions_
          .emplace(
              body,
              Description{
                  .structure = structures_found_.Of(
                      "!" + described.getHierarchicalPath()),
                  .named = {}})
          .first->second.structure;
    }
    // A unit is a unit of one definition: two cells of one name in two
    // libraries (LRM 33.2.1) may publish alike and are still two.
    std::string written = DefinitionNameOf(described) + "|" +
                          hir::StructureBytes(*declared, reference, reference);
    while (!blocks.empty()) {
      auto block = blocks.extract(blocks.begin());
      block_class_of_.insert_or_assign(
          std::pair{body, std::move(block.key())}, block.mapped());
    }
    being_described_.pop_back();
    return descriptions_
        .emplace(
            body,
            Description{
                .structure = structures_found_.Of(std::move(written)),
                .named = {named.begin(), named.end()}})
        .first->second.structure;
  }

  // The unit the lowering of `asked` is, as the digest of what it publishes
  // and the unit of each instance outside it that what it publishes names --
  // what its code alone reaches is the code's, and no referrer compiles
  // against it. Every lowering on a cycle of units turning on one another is
  // written by its own place instead, which keeps it apart from every other
  // and never takes two for one.
  auto UnitOf(const slang::ast::InstanceSymbol& asked) -> std::uint64_t {
    const slang::ast::InstanceSymbol& inst = *Serving(&asked);
    const Body body = &CanonicalBodyOf(inst);
    if (const Body asked_body = &CanonicalBodyOf(asked); body != asked_body) {
      serving_body_of_.emplace(asked_body, body);
    }
    if (const auto kept = units_.find(body); kept != units_.end()) {
      return kept->second;
    }
    const slang::ast::InstanceSymbol& described = InstantiationOf(*body);
    const std::string own = "~" + described.getHierarchicalPath();
    const auto on_the_way = [&](const std::vector<Body>& stack) {
      return std::ranges::find(stack, body);
    };
    if (const auto from = on_the_way(being_classed_);
        from != being_classed_.cend()) {
      cyclic_.insert(from, being_classed_.cend());
      return units_found_.Of(own);
    }
    if (on_the_way(being_described_) != being_described_.end()) {
      cyclic_.insert(body);
      return units_found_.Of(own);
    }
    being_classed_.push_back(body);
    std::string written = Hex(StructureOf(described));
    const std::vector<const slang::ast::InstanceSymbol*> reached =
        ReachedFrom(described);
    for (const std::size_t at : descriptions_.at(body).named) {
      written += std::format("|{}:{}", at, Hex(UnitOf(*reached.at(at))));
    }
    being_classed_.pop_back();
    if (cyclic_.contains(body)) written = own;
    const std::uint64_t unit = units_found_.Of(std::move(written));
    unit_names_.try_emplace(
        unit, DefinitionNameOf(described) + "__" + Hex(unit));
    return units_.emplace(body, unit).first->second;
  }

  // The instances outside `inst` that what the design fixed for it reaches:
  // the instances declaring a type a parameter is fixed to (LRM 6.20.3), the
  // interfaces its interface ports are bound to (LRM 25.3), the instances the
  // names it and those below it write land in (LRM 23.8), and the instance
  // declaring its definition (LRM 23.4), in that order. Each keeps its place
  // where it reaches one instance twice, so a place means the same in every
  // instance of one lowering, whichever instances each holds.
  auto ReachedFrom(const slang::ast::InstanceSymbol& inst)
      -> std::vector<const slang::ast::InstanceSymbol*> {
    std::vector<const slang::ast::InstanceSymbol*> found;
    for (const auto* argument : InstantiationArguments(inst.body)) {
      if (const auto* type =
              argument->symbol.as_if<slang::ast::TypeParameterSymbol>()) {
        InstancesDeclaring(type->targetType.getType(), found);
      }
    }
    for (const auto* connection : inst.getPortConnections()) {
      if (connection->port.kind != slang::ast::SymbolKind::InterfacePort) {
        continue;
      }
      for (const slang::ast::InstanceSymbol* bound :
           ConnectedInterfaceOf(connection->getIfaceConn()).instances) {
        found.push_back(bound);
      }
    }
    for (const ClimbAnchor& name : instances_->LandingsOf(inst)) {
      if (const auto* at = InstanceAt(*name.scope)) found.push_back(at);
      for (const slang::ast::Scope* passed : name.blocks_passed) {
        if (const auto* at = InstanceAt(*passed)) found.push_back(at);
      }
    }
    const slang::ast::DefinitionSymbol& definition = inst.getDefinition();
    if (IsNested(definition)) {
      const slang::ast::InstanceBodySymbol& declaring =
          BodyDeclaring(definition);
      if (declaring.parentInstance != nullptr) {
        found.push_back(declaring.parentInstance);
      }
    }
    std::erase_if(found, [&](const slang::ast::InstanceSymbol* target) {
      return Inside(*target, inst);
    });
    return found;
  }

  // The class of each block of every lowering described, taken out of the
  // grouping once it is done.
  [[nodiscard]] auto TakeBlockClasses() -> BlockClasses {
    return std::exchange(block_class_of_, {});
  }

  // Each body met that the lowering of another's serves, and that other,
  // taken out of the grouping once it is done.
  [[nodiscard]] auto TakeServingBodies() -> std::unordered_map<Body, Body> {
    return std::exchange(serving_body_of_, {});
  }

  [[nodiscard]] auto Generates() const -> const GenerateConstructs& {
    return *generates_;
  }

  // The unit of every lowering met, the ones grouping reached on its way
  // included, by its body, taken out of the grouping once it is done.
  [[nodiscard]] auto TakeUnits() -> std::unordered_map<Body, std::uint64_t> {
    return std::exchange(units_, {});
  }

  // The name of each of those units, its definition and the digest of what it
  // publishes, taken out of the grouping once it is done.
  [[nodiscard]] auto TakeUnitNames()
      -> std::unordered_map<std::uint64_t, std::string> {
    return std::exchange(unit_names_, {});
  }

 private:
  // The instance whose lowering serves `inst`: `inst` itself, or, at or inside
  // a virtual interface instance that an instance of the design serves, the
  // instance at the same place in that one.
  auto Serving(const slang::ast::InstanceSymbol* inst) const
      -> const slang::ast::InstanceSymbol* {
    const slang::ast::InstanceSymbol* virtual_instance =
        VirtualInterfaceInstanceOf(*inst);
    if (virtual_instance == nullptr) return inst;
    const auto served = serving_instance_of_.find(virtual_instance);
    if (served == serving_instance_of_.end()) return inst;
    if (inst == virtual_instance) return served->second;
    return &CounterpartUnder(
        *inst, virtual_instance->body, served->second->body);
  }

  static auto InstanceAt(const slang::ast::Scope& scope)
      -> const slang::ast::InstanceSymbol* {
    if (const auto* body =
            scope.asSymbol().as_if<slang::ast::InstanceBodySymbol>()) {
      return body->parentInstance;
    }
    return Enclosing(scope.asSymbol());
  }

  const ElaboratedInstances* instances_;
  const GenerateConstructs* generates_;
  const DeclareLowering* declare_;
  // The instance of the design serving each virtual interface instance that
  // has one.
  std::unordered_map<
      const slang::ast::InstanceSymbol*, const slang::ast::InstanceSymbol*>
      serving_instance_of_;
  std::unordered_map<Body, Body> serving_body_of_;
  Interned structures_found_{"published structures"};
  Interned units_found_{"classes"};
  Interned blocks_found_{"block classes"};
  // What each lowering described publishes, and which of the instances it
  // reaches that names, by position, in order.
  struct Description {
    std::uint64_t structure;
    std::vector<std::size_t> named;
  };
  std::unordered_map<Body, Description> descriptions_;
  std::unordered_map<Body, std::uint64_t> units_;
  std::unordered_map<std::uint64_t, std::string> unit_names_;
  // The lowerings being described and those whose unit is being worked out,
  // outermost first.
  std::vector<Body> being_described_;
  std::vector<Body> being_classed_;
  std::unordered_set<Body> cyclic_;
  BlockClasses block_class_of_;
};

auto GroupingNames::NameOf(const slang::ast::InstanceSymbol& inst) const
    -> std::string {
  if (&CanonicalBodyOf(inst) == &CanonicalBodyOf(*described_)) return "s";
  // A virtual interface instance is held by no instance of the design,
  // whichever scope the front end placed it in.
  if (!Inside(inst, *described_) ||
      VirtualInterfaceInstanceOf(inst) !=
          VirtualInterfaceInstanceOf(*described_)) {
    return OutsideNameOf(inst);
  }
  // A scope publishes how many objects each declaration it holds stands for,
  // never which unit each is, so what it publishes names no instance it holds.
  throw InternalError(
      std::format(
          "Grouping: what '{}' publishes named '{}', an instance it holds -- "
          "please report this as a bug",
          described_->getHierarchicalPath(), inst.getHierarchicalPath()));
}

auto GroupingNames::BlockStepOf(const slang::ast::GenerateBlockSymbol& block)
    const -> support::GenerateBlockStep {
  return PathStepOf(block, grouping_->Generates());
}

auto GroupingNames::OutsideNameOf(const slang::ast::InstanceSymbol& inst) const
    -> std::string {
  std::optional<std::size_t> first;
  for (std::size_t at = 0; at < reached_->size(); ++at) {
    if ((*reached_)[at] != &inst) continue;
    named_->insert(at);
    if (!first.has_value()) first = at;
  }
  if (first.has_value()) return std::format("x{}", *first);
  return "c:" + Hex(grouping_->UnitOf(inst));
}

// The name every specialization of the generic `cls` is one of has in common:
// the unit declaring the generic, and the classes around it and it.
auto GenericNameOf(const slang::ast::ClassType& cls, const InstanceNames& names)
    -> std::string {
  std::string name = CompilationUnitName(DeclaringCompilationUnit(cls), names);
  name += '_';
  for (const support::DefPathData& step : DefPathOf(cls, names).data) {
    name += '_';
    name += std::get<support::ClassStep>(step).name;
  }
  return name;
}

// Finds the unit of each specialization asked for, and of each it turns on on
// the way.
class SpecializationGrouping {
 public:
  SpecializationGrouping(
      const std::vector<const slang::ast::ClassType*>& specializations,
      const InstanceNames& names, const DeclareSpecialization& declare)
      : names_(&names), declare_(&declare) {
    for (const slang::ast::ClassType* cls : specializations) {
      by_name_.emplace(CompilationUnitName(*cls, names), cls);
    }
  }

  // The unit of what is named `name`: `name` itself where it is no
  // specialization being grouped. Every specialization on a cycle of ones
  // turning on one another is a unit of its own, as every lowering on one is.
  auto UnitOf(const std::string& name) -> std::string {
    const auto found = by_name_.find(name);
    if (found == by_name_.end()) return name;
    if (const auto kept = units_.find(name); kept != units_.end()) {
      return kept->second;
    }
    if (const auto from = std::ranges::find(on_the_way_, name);
        from != on_the_way_.end()) {
      cyclic_.insert(from, on_the_way_.end());
      return name;
    }
    on_the_way_.push_back(name);
    std::optional<std::string> written = StructureOf(name, *found->second);
    on_the_way_.pop_back();
    std::string unit = name;
    if (written.has_value() && !cyclic_.contains(name)) {
      const std::string generic = GenericNameOf(*found->second, *names_);
      unit = generic + "__" +
             Hex(structures_found_.Of(generic + "|" + *std::move(written)));
    }
    return units_.emplace(name, std::move(unit)).first->second;
  }

  [[nodiscard]] auto TakeUnits()
      -> std::unordered_map<std::string, std::string> {
    return std::exchange(units_, {});
  }

 private:
  // What the specialization named `name` publishes, or nothing where no other
  // can share its unit, one that fails to declare among them, which stops the
  // compile once grouping returns.
  auto StructureOf(const std::string& name, const slang::ast::ClassType& cls)
      -> std::optional<std::string> {
    const std::optional<hir::UnitSignature> declared = (*declare_)(cls);
    if (!declared.has_value()) return std::nullopt;
    const auto within = [](std::string_view of, const support::DefPath& path) {
      return std::format("{}|{}", of, support::DefPathIdentity(path));
    };
    const hir::ReferenceBytes reference = [&](const std::string& unit_name,
                                              const support::DefPath& path) {
      return within(unit_name == name ? "s" : "u:" + UnitOf(unit_name), path);
    };
    std::unordered_map<std::string, std::size_t> held;
    const hir::ReferenceBytes handle = [&](const std::string& unit_name,
                                           const support::DefPath& path) {
      if (unit_name == name) return within("s", path);
      const std::size_t next = held.size();
      return std::format(
          "h{}", held.try_emplace(within(unit_name, path), next).first->second);
    };
    return hir::StructureBytes(*declared, reference, handle);
  }

  const InstanceNames* names_;
  const DeclareSpecialization* declare_;
  std::unordered_map<std::string, const slang::ast::ClassType*> by_name_;
  std::unordered_map<std::string, std::string> units_;
  Interned structures_found_{"published structures"};
  // The specializations whose unit is being worked out, outermost first.
  std::vector<std::string> on_the_way_;
  std::unordered_set<std::string> cyclic_;
};

}  // namespace

auto UnitNames::UnitOfSpecialization(const std::string& specialization) const
    -> std::string {
  const auto unit = unit_of_specialization_.find(specialization);
  return unit == unit_of_specialization_.end() ? specialization : unit->second;
}

auto UnitNames::ServingBodyOf(const slang::ast::InstanceBodySymbol& body) const
    -> const slang::ast::InstanceBodySymbol& {
  const auto serving = serving_body_of_.find(&body);
  return serving == serving_body_of_.end() ? body : *serving->second;
}

auto UnitNames::NameOf(const slang::ast::InstanceSymbol& inst) const
    -> std::string {
  const auto unit = unit_of_.find(&ServingBodyOf(CanonicalBodyOf(inst)));
  if (unit == unit_of_.end()) {
    throw InternalError(
        std::format(
            "UnitNames: '{}' was grouped into no unit",
            inst.getHierarchicalPath()));
  }
  return unit_names_.at(unit->second);
}

// An instance of the design names the type of its interface and parameters,
// whose unit is that of the virtual interface instance made for the type
// where the design names one; elsewhere no code holds the type, and the
// instance's own unit is the answer.
auto UnitNames::InterfaceNameOf(const slang::ast::InstanceSymbol& iface) const
    -> std::string {
  if (VirtualInterfaceInstanceOf(iface) == nullptr) {
    for (const slang::ast::InstanceSymbol* virtual_instance :
         virtual_interface_instances_) {
      if (virtual_instance->body.hasSameType(iface.body)) {
        return NameOf(*virtual_instance);
      }
    }
  }
  return NameOf(iface);
}

auto UnitNames::BlockStepOf(const slang::ast::GenerateBlockSymbol& block) const
    -> support::GenerateBlockStep {
  support::DefPath path;
  const slang::ast::Symbol* at = &block;
  while (at->kind != slang::ast::SymbolKind::InstanceBody) {
    if (const auto* enclosing = at->as_if<slang::ast::GenerateBlockSymbol>()) {
      path.data.emplace_back(PathStepOf(*enclosing, *generates_));
    }
    at = &at->getParentScope()->asSymbol();
  }
  std::ranges::reverse(path.data);
  // A block of an instance lowered with another stands at the same path in
  // that one's body.
  const auto* body = &ServingBodyOf(CanonicalBodyOf(
      InstantiationOf(at->as<slang::ast::InstanceBodySymbol>())));
  const auto found = block_class_of_.find(std::pair{body, path});
  if (found == block_class_of_.end()) {
    throw InternalError(
        std::format(
            "UnitNames: block '{}' of '{}' was published by no lowering",
            block.name, InstantiationOf(*body).getHierarchicalPath()));
  }
  support::GenerateBlockStep step =
      std::get<support::GenerateBlockStep>(path.data.back());
  step.distinguisher = found->second;
  return step;
}

auto UnitNames::BlockClassPathsOf(const slang::ast::InstanceSymbol& inst) const
    -> std::vector<support::DefPath> {
  const auto* body = &ServingBodyOf(CanonicalBodyOf(inst));
  // Each step of a block's path is a block around it, or the block itself,
  // told apart by its own class.
  const auto class_path = [&](const support::DefPath& found) {
    support::DefPath path;
    support::DefPath prefix;
    for (const support::DefPathData& step : found.data) {
      prefix.data.push_back(step);
      auto block = std::get<support::GenerateBlockStep>(step);
      block.distinguisher = block_class_of_.at(std::pair{body, prefix});
      path.data.emplace_back(std::move(block));
    }
    return path;
  };
  std::vector<support::DefPath> paths;
  for (auto it =
           block_class_of_.lower_bound(std::pair{body, support::DefPath{}});
       it != block_class_of_.end() && it->first.first == body; ++it) {
    paths.push_back(class_path(it->first.second));
  }
  return paths;
}

auto GroupLowerings(
    const ElaboratedInstances& instances, const GenerateConstructs& generates,
    const std::vector<const slang::ast::InstanceSymbol*>& lowered,
    const DeclareLowering& declare) -> std::unique_ptr<UnitNames> {
  std::vector<const slang::ast::InstanceSymbol*> virtual_interface_instances;
  for (const slang::ast::InstanceSymbol* inst : lowered) {
    if (VirtualInterfaceInstanceOf(*inst) == inst) {
      virtual_interface_instances.push_back(inst);
    }
  }
  Grouping grouping(
      instances, generates, lowered, virtual_interface_instances, declare);
  for (const slang::ast::InstanceSymbol* inst : lowered) {
    grouping.UnitOf(*inst);
  }
  return std::make_unique<UnitNames>(
      grouping.TakeUnits(), grouping.TakeUnitNames(),
      grouping.TakeBlockClasses(), grouping.TakeServingBodies(),
      std::move(virtual_interface_instances), generates);
}

auto GroupSpecializations(
    const std::vector<const slang::ast::ClassType*>& specializations,
    const InstanceNames& names, const DeclareSpecialization& declare)
    -> std::unordered_map<std::string, std::string> {
  SpecializationGrouping grouping(specializations, names, declare);
  for (const slang::ast::ClassType* cls : specializations) {
    grouping.UnitOf(CompilationUnitName(*cls, names));
  }
  return grouping.TakeUnits();
}

}  // namespace lyra::lowering::ast_to_hir
