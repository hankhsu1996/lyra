#pragma once

// Which lowerings of the design are one unit: those whose published
// structures read alike once every reference in them is written by what it
// reaches rather than by which instance it names.
//
// A referrer compiles against exactly what an instance publishes, so the unit
// a lowering is, is the unit of every lowering publishing alike. What it
// publishes names no instance it holds -- a held scope is written by its name
// and its dimensions, never by what that one publishes -- and two kinds of
// other instance, each written by what tells two such references apart:
//
// - one outside it that its text reaches -- an ancestor declaring a type it is
//   handed, an interface it is bound to, a scope a name lands in -- by where it
//   stands among those, so that two lowerings reaching different instances of
//   one unit read alike; the units of those instances are added afterwards,
//   top-down, to make the unit;
// - any other, by its unit.
//
// A type naming an interface (LRM 25.9) names none of these: it names the
// interface and its parameters, and is written by them. So it reads alike
// wherever the front end placed the virtual interface instance it made for the
// type, and in a lowering of that interface itself, whose unit is not found
// yet.
//
// A generate block's class is a class of its own, written the same way from
// what the block itself declares, so another alternative or another block of
// the unit renames no class but its own. A unit is named by its definition and
// the digest of all of it, so the name moves only where what referrers compile
// against moves.
//
// The specializations of a generic class (LRM 8.25) are grouped the same way,
// once the units above are found, and what one publishes names no instance at
// all. A handle is alike whatever class it is of (LRM 8.4), so the class of one
// that a specialization publishes is written by where it first appears; a class
// it extends or implements, and a type whose declaration decides a layout, by
// its unit.

#include <cstdint>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/lowering/ast_to_hir/elaborated_instances.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/support/def_path.hpp"

namespace slang::ast {
class ClassType;
class GenerateBlockSymbol;
class InstanceBodySymbol;
class InstanceSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// Takes each generate block's class as a lowering publishes it, with what the
// lowering has published so far, every block a block holds before that block.
// The classes taken this way are not kept in what the lowering publishes.
using BlockClassConsumer = std::function<void(
    const hir::UnitSignature& published,
    const hir::ScopeClassSignature& block)>;

// What one lowering publishes, declared from `instance` under `names` with
// each block's class handed to `block_classes` instead, or nothing where it
// fails to declare.
using DeclareLowering = std::function<std::optional<hir::UnitSignature>(
    const slang::ast::InstanceSymbol& instance, const InstanceNames& names,
    const BlockClassConsumer& block_classes)>;

// The digest of each generate block's class, by the body holding it and where
// the block stands there.
using BlockClasses = std::map<
    std::pair<const slang::ast::InstanceBodySymbol*, support::DefPath>,
    std::uint64_t>;

// The naming of the stage that lowers bodies: another instance by the unit its
// lowering is, and a block by the class it is inside its unit.
class UnitNames final : public InstanceNames {
 public:
  UnitNames(
      std::unordered_map<const slang::ast::InstanceBodySymbol*, std::uint64_t>
          unit_of,
      std::unordered_map<std::uint64_t, std::string> unit_names,
      BlockClasses block_class_of,
      std::unordered_map<
          const slang::ast::InstanceBodySymbol*,
          const slang::ast::InstanceBodySymbol*>
          serving_body_of,
      std::vector<const slang::ast::InstanceSymbol*>
          virtual_interface_instances,
      const GenerateConstructs& generates)
      : unit_of_(std::move(unit_of)),
        unit_names_(std::move(unit_names)),
        block_class_of_(std::move(block_class_of)),
        serving_body_of_(std::move(serving_body_of)),
        virtual_interface_instances_(std::move(virtual_interface_instances)),
        generates_(&generates) {
  }

  [[nodiscard]] auto NameOf(const slang::ast::InstanceSymbol& inst) const
      -> std::string override;
  [[nodiscard]] auto InterfaceNameOf(
      const slang::ast::InstanceSymbol& iface) const -> std::string override;
  [[nodiscard]] auto BlockStepOf(const slang::ast::GenerateBlockSymbol& block)
      const -> support::GenerateBlockStep override;
  [[nodiscard]] auto UnitOfSpecialization(
      const std::string& specialization) const -> std::string override;

  // Takes the unit of each class specialization grouped, by the
  // specialization's name.
  void NameSpecializationUnits(
      std::unordered_map<std::string, std::string> units) {
    unit_of_specialization_ = std::move(units);
  }

  // The class path of every generate block the lowering of `inst` built, as
  // its unit publishes the block's class.
  [[nodiscard]] auto BlockClassPathsOf(const slang::ast::InstanceSymbol& inst)
      const -> std::vector<support::DefPath>;

 private:
  // The body whose lowering serves `body`.
  [[nodiscard]] auto ServingBodyOf(const slang::ast::InstanceBodySymbol& body)
      const -> const slang::ast::InstanceBodySymbol&;

  // The digest of the unit of each lowering, by the body it is lowered from.
  std::unordered_map<const slang::ast::InstanceBodySymbol*, std::uint64_t>
      unit_of_;
  // The name of each unit, by its digest.
  std::unordered_map<std::uint64_t, std::string> unit_names_;
  BlockClasses block_class_of_;
  // The body of the instance of the design serving each body of a virtual
  // interface instance, or inside one, where the design holds an instance
  // elaborated alike; such a body is lowered by none.
  std::unordered_map<
      const slang::ast::InstanceBodySymbol*,
      const slang::ast::InstanceBodySymbol*>
      serving_body_of_;
  // The virtual interface instance the front end made for each virtual
  // interface type the design names.
  std::vector<const slang::ast::InstanceSymbol*> virtual_interface_instances_;
  const GenerateConstructs* generates_;
  // The unit of each class specialization grouped, by its own name.
  std::unordered_map<std::string, std::string> unit_of_specialization_;
};

// The units of the lowerings `lowered` holds -- the instance each is lowered
// for -- each declared through `declare`.
[[nodiscard]] auto GroupLowerings(
    const ElaboratedInstances& instances, const GenerateConstructs& generates,
    const std::vector<const slang::ast::InstanceSymbol*>& lowered,
    const DeclareLowering& declare) -> std::unique_ptr<UnitNames>;

// What one class specialization publishes, or nothing where it fails to
// declare.
using DeclareSpecialization = std::function<std::optional<hir::UnitSignature>(
    const slang::ast::ClassType& specialization)>;

// The unit of each specialization `specializations` holds, by its name in
// `names`, each declared through `declare` under that name.
[[nodiscard]] auto GroupSpecializations(
    const std::vector<const slang::ast::ClassType*>& specializations,
    const InstanceNames& names, const DeclareSpecialization& declare)
    -> std::unordered_map<std::string, std::string>;

}  // namespace lyra::lowering::ast_to_hir
