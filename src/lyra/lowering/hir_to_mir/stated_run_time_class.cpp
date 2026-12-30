#include "lyra/lowering/hir_to_mir/stated_run_time_class.hpp"

#include <algorithm>
#include <format>
#include <functional>
#include <map>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/instance_position.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/run_time_class_reference.hpp"
#include "lyra/hir/stated_run_time_class.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Works out what each stated run-time class holds of its supertypes, as linking
// one the run loads does, and states it.
class Definer {
 public:
  Definer(
      mir::CompilationUnit& unit, const hir::StatedRunTimeClasses& stated,
      const DesignInstantiations& lowerings,
      const std::function<mir::ClassId(const hir::ClassKey&)>& class_of)
      : unit_(&unit),
        stated_(&stated),
        lowerings_(&lowerings),
        class_of_(&class_of) {
  }

  // States a run-time class of no instance whole.
  void Define(const hir::ProgramRunTimeClass& name) {
    using abi::RunTimeClass;
    const hir::StatedRunTimeClass& stated = Stated(name);
    const mir::TypeId object = mir::ObjectRootPointer(unit_->types);
    const mir::StaticVariableId statics = unit_->static_variables.Add(
        mir::StaticVariableDecl{.type = object, .defining_unit = std::nullopt});
    mir::LibraryRecordBuilder<RunTimeClass> record(*unit_);
    SetWhatCodeReads(record, stated);
    record.Set(&RunTimeClass::prepare, PrepareOf(record, name, stated));
    record.Set(&RunTimeClass::definition, DefinitionAddress(stated.cls));
    record.Set(
        &RunTimeClass::instances,
        View(record.TypeOf(&RunTimeClass::instances), {}));
    record.Set(
        &RunTimeClass::primary_supers,
        View(record.TypeOf(&RunTimeClass::primary_supers), SupersOf(name)));
    record.Set(
        &RunTimeClass::transitive_interfaces,
        View(
            record.TypeOf(&RunTimeClass::transitive_interfaces),
            InterfacesOf(name)));
    std::vector<mir::ConstantValue> references;
    references.reserve(stated.references.size());
    for (const hir::RunTimeClassReference& named : stated.references) {
      references.push_back(RunTimeClassOrNull(named));
    }
    record.Set(
        &RunTimeClass::resolved_classes,
        ViewOfEntries(
            record.TypeOf(&RunTimeClass::resolved_classes),
            std::move(references)));
    record.Set(
        &RunTimeClass::statics,
        mir::AddressConstant(
            mir::StaticVariableRef{.variable = statics}, object));
    record.Set(&RunTimeClass::loaded, mir::NullConstant());
    unit_->DefineStaticData(KeyOf(name), std::move(record).Build());
  }

  // States what the run makes each run-time class of instances from.
  void Define(const hir::RunTimeClassPattern& name) {
    using abi::RunTimeClassPattern;
    const hir::StatedRunTimeClass& stated = Stated(name);
    mir::LibraryRecordBuilder<RunTimeClassPattern> record(*unit_);
    SetWhatCodeReads(record, stated);
    record.Set(&RunTimeClassPattern::prepare, PrepareOf(record, name, stated));
    record.Set(&RunTimeClassPattern::base, ReferenceTo(stated.base));
    const auto set_references = [&](auto member, const auto& named) {
      std::vector<mir::ConstantValue> references;
      references.reserve(named.size());
      for (const std::optional<hir::RunTimeClassReference>& of : named) {
        references.push_back(ReferenceTo(of));
      }
      record.Set(
          member, ViewOfEntries(record.TypeOf(member), std::move(references)));
    };
    set_references(
        &RunTimeClassPattern::local_interfaces, stated.local_interfaces);
    set_references(&RunTimeClassPattern::declared, stated.declared);
    set_references(&RunTimeClassPattern::resolved_classes, stated.references);
    set_references(
        &RunTimeClassPattern::definition_classes,
        std::views::transform(
            stated.definitions, &hir::StatedClass::run_time_class));
    set_references(
        &RunTimeClassPattern::method_classes,
        std::views::transform(
            stated.methods, &hir::StatedMethod::run_time_class));
    set_references(
        &RunTimeClassPattern::static_classes,
        std::views::transform(stated.statics, KeptBy));
    unit_->DefineStaticData(KeyOf(name), std::move(record).Build());
  }

 private:
  static auto KeyOf(const hir::ProgramRunTimeClass& name)
      -> mir::ProgramRunTimeClass {
    return mir::ProgramRunTimeClass{
        .specialization = name.specialization, .class_path = name.class_path};
  }
  static auto KeyOf(const hir::RunTimeClassPattern& name)
      -> mir::RunTimeClassPattern {
    return mir::RunTimeClassPattern{
        .specialization = name.specialization, .class_path = name.class_path};
  }

  // The run-time class keeping the static property `property`, where one does.
  static auto KeptBy(const hir::StatedStatic& property)
      -> std::optional<hir::RunTimeClassReference> {
    return std::visit(
        Overloaded{
            [](const hir::StatedStaticOfClass&)
                -> std::optional<hir::RunTimeClassReference> {
              return std::nullopt;
            },
            [](const hir::StatedStaticOfRunTimeClass& kept)
                -> std::optional<hir::RunTimeClassReference> {
              return kept.run_time_class;
            }},
        property);
  }

  // Fills in the part of `record` that does not depend on what the class is a
  // type of: the name, and what the class's code reads at a position.
  template <typename Record>
  void SetWhatCodeReads(
      mir::LibraryRecordBuilder<Record>& record,
      const hir::StatedRunTimeClass& stated) const {
    const auto set_entries = [&](auto member, const auto& named,
                                 const auto& entry_of) {
      std::vector<mir::ConstantValue> entries;
      entries.reserve(named.size());
      for (const auto& of : named) {
        entries.push_back(entry_of(of));
      }
      record.Set(
          member, ViewOfEntries(record.TypeOf(member), std::move(entries)));
    };
    record.Set(
        &Record::name,
        mir::ConstantValue{mir::CStringValue{.text = stated.name}});
    set_entries(
        &Record::resolved_definitions, stated.definitions,
        [&](const hir::StatedClass& of) { return ResolvedDefinitionOf(of); });
    set_entries(
        &Record::resolved_methods, stated.methods,
        [&](const hir::StatedMethod& of) { return ResolvedMethodOf(of); });
    set_entries(
        &Record::resolved_statics, stated.statics,
        [&](const hir::StatedStatic& of) { return ResolvedStaticOf(of); });
    set_entries(
        &Record::resolved_values, stated.values,
        [&](const hir::StatedValue& of) { return AddressOf(of); });
  }

  // The code making the static properties of a run-time class `name` states,
  // as a member of `record`.
  template <typename Record>
  [[nodiscard]] auto PrepareOf(
      const mir::LibraryRecordBuilder<Record>& record, const auto& name,
      const hir::StatedRunTimeClass& stated) const -> mir::ConstantValue {
    return mir::AddressConstant(
        mir::ExternalObjectEntryRef{
            .unit_name = stated.cls.unit_name,
            .body_name = BodyOf(name.specialization),
            .object = mir::StaticsObject{.class_path = name.class_path}},
        record.TypeOf(&Record::prepare));
  }

  // The run-time class of no instance `named` is. What one of no instance names
  // is of none either, since a name reaching an instance would make the class a
  // type of that instance too.
  static auto Whole(const hir::RunTimeClassReference& named)
      -> const hir::ProgramRunTimeClass& {
    const auto* whole = std::get_if<hir::ProgramRunTimeClass>(&named);
    if (whole == nullptr) {
      throw InternalError(
          "hir_to_mir: a class that is a type of no instance names a run-time "
          "class of one -- please report this as a bug");
    }
    return *whole;
  }

  // How a pattern names the run-time class `named`, or that there is none.
  [[nodiscard]] auto ReferenceTo(
      const std::optional<hir::RunTimeClassReference>& named) const
      -> mir::ConstantValue {
    using abi::RunTimeClassReference;
    const auto* loaded =
        named.has_value() ? std::get_if<hir::RunTimeClassOnInstances>(&*named)
                          : nullptr;
    mir::LibraryRecordBuilder<RunTimeClassReference> record(*unit_);
    std::vector<mir::ConstantValue> positions;
    if (loaded != nullptr) {
      for (const hir::InstancePosition position : loaded->positions) {
        positions.push_back(mir::NumberConstant(position.value));
      }
    }
    record.Set(&RunTimeClassReference::stated, RunTimeClassOrNull(named));
    record.Set(
        &RunTimeClassReference::definition,
        loaded == nullptr ? mir::NullConstant()
                          : DefinitionAddress(loaded->cls));
    record.Set(
        &RunTimeClassReference::pattern,
        loaded == nullptr || !loaded->pattern.has_value()
            ? mir::NullConstant()
            : mir::ConstantValue{
                  mir::StaticDataAddress(*unit_, KeyOf(*loaded->pattern))});
    record.Set(
        &RunTimeClassReference::positions,
        ViewOfEntries(
            record.TypeOf(&RunTimeClassReference::positions),
            std::move(positions)));
    return std::move(record).Build();
  }

  [[nodiscard]] auto Stated(const hir::StatedRunTimeClassName& name) const
      -> const hir::StatedRunTimeClass& {
    const auto found = stated_->find(name);
    if (found == stated_->end()) {
      throw InternalError(
          "hir_to_mir: a run-time class is named that no specialization of the "
          "design has -- please report this as a bug");
    }
    return found->second;
  }

  // The body the code of `specialization` is.
  [[nodiscard]] auto BodyOf(const std::string& specialization) const
      -> const std::string& {
    const auto found = lowerings_->by_lowering.find(specialization);
    if (found == lowerings_->by_lowering.end()) {
      throw InternalError(
          std::format(
              "hir_to_mir: a run-time class is of specialization '{}', whose "
              "lowering was never recorded -- please report this as a bug",
              specialization));
    }
    return found->second.body;
  }

  [[nodiscard]] auto SupersOf(const hir::ProgramRunTimeClass& name) const
      -> std::vector<hir::ProgramRunTimeClass> {
    const hir::StatedRunTimeClass& stated = Stated(name);
    std::vector<hir::ProgramRunTimeClass> supers;
    if (stated.base.has_value()) supers = SupersOf(Whole(*stated.base));
    supers.push_back(name);
    return supers;
  }

  // Every interface class `name` is of, worked out once for each run-time
  // class: one reached along several ways would otherwise be worked out once
  // for each way, and the ways double with every level that joins two.
  auto InterfacesOf(const hir::ProgramRunTimeClass& name)
      -> const std::vector<hir::ProgramRunTimeClass>& {
    if (const auto known = interfaces_.find(name); known != interfaces_.end()) {
      return known->second;
    }
    const hir::StatedRunTimeClass& stated = Stated(name);
    std::vector<hir::ProgramRunTimeClass> interfaces;
    if (stated.base.has_value()) {
      interfaces = InterfacesOf(Whole(*stated.base));
    }
    const auto add_once = [&](const hir::ProgramRunTimeClass& reached) {
      if (!std::ranges::contains(interfaces, reached)) {
        interfaces.push_back(reached);
      }
    };
    for (const hir::RunTimeClassReference& named : stated.local_interfaces) {
      const hir::ProgramRunTimeClass& iface = Whole(named);
      for (const hir::ProgramRunTimeClass& reached : InterfacesOf(iface)) {
        add_once(reached);
      }
      add_once(iface);
    }
    return interfaces_.emplace(name, std::move(interfaces)).first->second;
  }

  // A view, of the type `view`, of the run-time classes `names`.
  [[nodiscard]] auto View(
      mir::TypeId view, std::span<const hir::ProgramRunTimeClass> names) const
      -> mir::ConstantValue {
    std::vector<mir::ConstantValue> entries;
    entries.reserve(names.size());
    for (const hir::ProgramRunTimeClass& name : names) {
      entries.emplace_back(mir::StaticDataAddress(*unit_, KeyOf(name)));
    }
    return ViewOfEntries(view, std::move(entries));
  }

  // The address of the definition of the class `cls`.
  [[nodiscard]] auto DefinitionAddress(const hir::ClassKey& cls) const
      -> mir::ConstantValue {
    return mir::ConstantValue{mir::StaticDataAddress(
        *unit_, mir::ClassDefinition{.cls = (*class_of_)(cls)})};
  }

  // The address of the run-time class `named`, or none where there is none or
  // the run loads it.
  [[nodiscard]] auto RunTimeClassOrNull(
      const std::optional<hir::RunTimeClassReference>& named) const
      -> mir::ConstantValue {
    if (!named.has_value()) return mir::NullConstant();
    return std::visit(
        Overloaded{
            [](const hir::RunTimeClassOnInstances&) {
              return mir::NullConstant();
            },
            [&](const hir::ProgramRunTimeClass& whole) {
              return mir::ConstantValue{
                  mir::StaticDataAddress(*unit_, KeyOf(whole))};
            }},
        *named);
  }

  [[nodiscard]] auto ResolvedDefinitionOf(const hir::StatedClass& named) const
      -> mir::ConstantValue {
    using abi::ResolvedDefinition;
    mir::LibraryRecordBuilder<ResolvedDefinition> record(*unit_);
    record.Set(&ResolvedDefinition::definition, DefinitionAddress(named.cls));
    record.Set(
        &ResolvedDefinition::run_time_class,
        RunTimeClassOrNull(named.run_time_class));
    return std::move(record).Build();
  }

  // The code of the method `method` and what it is entered with, and what it
  // accesses, where that is stated anywhere: a construction reports what it
  // reads as it runs (LRM 9.4.2), and nothing follows a call into a task.
  [[nodiscard]] auto ResolvedMethodOf(const hir::StatedMethod& method) const
      -> mir::ConstantValue {
    using abi::ResolvedMethod;
    const bool states_accesses =
        method.name.has_value() &&
        ReportParamTypeOf(*unit_, method.kind).has_value();
    const mir::ClassId cls = (*class_of_)(method.cls);
    mir::LibraryRecordBuilder<ResolvedMethod> record(*unit_);
    record.Set(
        &ResolvedMethod::code,
        mir::AddressConstant(
            mir::MethodRef{.of = cls, .name = method.name},
            mir::ErasedFunction(unit_->types)));
    record.Set(
        &ResolvedMethod::accesses,
        states_accesses
            ? mir::ConstantValue{mir::StaticDataAddress(
                  *unit_,
                  mir::MethodAccesses{.cls = cls, .name = *method.name})}
            : mir::NullConstant());
    record.Set(
        &ResolvedMethod::run_time_class,
        RunTimeClassOrNull(method.run_time_class));
    return std::move(record).Build();
  }

  // Where the static property `property` lies, and what initializes it: the
  // program's one cell and the namespace of the unit declaring it, or the
  // run-time class keeping it and which of those it keeps.
  [[nodiscard]] auto ResolvedStaticOf(const hir::StatedStatic& property) const
      -> mir::ConstantValue {
    using abi::ResolvedStatic;
    mir::LibraryRecordBuilder<ResolvedStatic> record(*unit_);
    std::visit(
        Overloaded{
            [&](const hir::StatedStaticOfClass& named) {
              record.Set(
                  &ResolvedStatic::cell,
                  mir::AddressConstant(
                      mir::NamedStaticPropertyRef{
                          .of = (*class_of_)(named.cls), .name = named.name},
                      unit_->builtins.void_type));
              record.Set(
                  &ResolvedStatic::initialize,
                  mir::AddressConstant(
                      mir::BringUpRef{
                          .unit_name = named.cls.unit_name,
                          .entry = mir::BringUpEntry::kInitializeStorage},
                      mir::ErasedFunction(unit_->types)));
              record.Set(&ResolvedStatic::run_time_class, mir::NullConstant());
              record.Set(&ResolvedStatic::position, mir::NumberConstant(0));
            },
            [&](const hir::StatedStaticOfRunTimeClass& kept) {
              record.Set(&ResolvedStatic::cell, mir::NullConstant());
              record.Set(&ResolvedStatic::initialize, mir::NullConstant());
              record.Set(
                  &ResolvedStatic::run_time_class,
                  RunTimeClassOrNull(kept.run_time_class));
              record.Set(
                  &ResolvedStatic::position,
                  mir::NumberConstant(kept.property.value));
            }},
        property);
    return std::move(record).Build();
  }

  // The address of `held` as data.
  [[nodiscard]] auto AddressOf(const hir::StatedValue& held) const
      -> mir::ConstantValue {
    mir::ConstantDecl data = std::visit(
        Overloaded{
            [&](const hir::StatedIntegral& integral) {
              const mir::IntegralType type{
                  .bit_width = integral.value.width,
                  .signedness = integral.signedness == hir::Signedness::kSigned
                                    ? mir::Signedness::kSigned
                                    : mir::Signedness::kUnsigned,
                  .state_kind =
                      integral.state_kind == hir::IntegralStateKind::kFourState
                          ? mir::IntegralStateKind::kFourState
                          : mir::IntegralStateKind::kTwoState};
              return mir::ConstantDecl{
                  .type = unit_->types.Intern(mir::Type{type}),
                  .value = mir::ConstantValue{mir::IntegralValue{
                      .planes = mir::CanonicalIntegralConstant(
                          type, LowerHirIntegralConstant(integral.value))}}};
            },
            [&](const hir::StatedReal& real) {
              return mir::ConstantDecl{
                  .type = unit_->types.Intern(
                      mir::Type{mir::RealType{.width = real.width}}),
                  .value = mir::ConstantValue{
                      mir::FloatingValue{.value = real.value.Value()}}};
            },
            [&](const std::string& text) {
              return mir::ConstantDecl{
                  .type =
                      unit_->types.Intern(mir::Type{mir::MachineCStringType{}}),
                  .value = mir::ConstantValue{mir::CStringValue{.text = text}}};
            }},
        held);
    const mir::TypeId type = data.type;
    return mir::AddressConstant(
        mir::ConstantRef{.constant = unit_->constants.Intern(std::move(data))},
        type);
  }

  // A view, of the type `view`, of `entries`.
  [[nodiscard]] auto ViewOfEntries(
      mir::TypeId view, std::vector<mir::ConstantValue> entries) const
      -> mir::ConstantValue {
    return mir::ViewOf(
        *unit_, unit_->types.Get(view).Get<mir::MachineSpanType>().element,
        std::move(entries));
  }

  mir::CompilationUnit* unit_;
  const hir::StatedRunTimeClasses* stated_;
  const DesignInstantiations* lowerings_;
  const std::function<mir::ClassId(const hir::ClassKey&)>* class_of_;
  std::map<hir::ProgramRunTimeClass, std::vector<hir::ProgramRunTimeClass>>
      interfaces_;
};

}  // namespace

void DefineRunTimeClasses(
    mir::CompilationUnit& unit, const hir::StatedRunTimeClasses& stated,
    const DesignInstantiations& lowerings,
    const std::function<mir::ClassId(const hir::ClassKey&)>& class_of) {
  Definer definer(unit, stated, lowerings, class_of);
  for (const auto& [name, _] : stated) {
    std::visit([&](const auto& named) { definer.Define(named); }, name);
  }
}

}  // namespace lyra::lowering::hir_to_mir
