#include "lyra/lowering/hir_to_mir/class_definition.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/library_records.hpp"
#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/construction_table.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/lowering/hir_to_mir/library_entry_body.hpp"
#include "lyra/mir/block_body_ordinal.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/dispatch_table.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/lexical_scope_ordinal.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_declaration_ref.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::lowering::hir_to_mir {

auto BuildDefinitionRead(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ClassId of)
    -> mir::ExprId {
  return mir::BuildDataAddress(
      unit, mir::StaticDataAddress(unit, mir::ClassDefinition{.cls = of}),
      block);
}

namespace {

// What a class tells the runtime library is constants of the unit, each stated
// as the value it is: a structure the library declares, composed from a part
// for each member it declares. For a class `Mid` an instance of the design
// hierarchy is built of, exporting one task as `bump` (LRM 35.5):
//
//   const array<ScopeCallable, 1> exports = {{{"bump", &Mid::bump_entry}}};
//   const ScopeInfo info = {
//       {&definition, ..., ConstantSpan(&exports)}, ...};
//   const array<InterfaceRow, 0> rows = {};
//   const ObjectDefinition Mid::definition =
//       {nullptr, &info, nullptr, &Mid::end, ConstantSpan(&rows),
//        &Mid::methods};
//
// A table is an array constant of the unit, and whatever points at one holds a
// view of all of it.

auto ReadOnlyPointerTo(const mir::CompilationUnit& unit, mir::TypeId pointee)
    -> mir::TypeId {
  return unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = pointee,
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kReadOnly}});
}

auto Name(std::string_view text) -> mir::ConstantValue {
  return mir::ConstantValue{mir::CStringValue{.text = std::string{text}}};
}

// `callable`, as the code it is: `&Mid::bump_entry`.
auto Function(const mir::CompilationUnit& unit, mir::CallableId callable)
    -> mir::ConstantValue {
  return mir::AddressConstant(
      mir::FunctionRef{.callable = callable},
      mir::FunctionTypeOf(unit.types, unit.callables.Get(callable).code));
}

// What the address of a record of the library's structure `Record` is a value
// of.
template <typename Record>
auto RecordPointerType(const mir::CompilationUnit& unit) -> mir::TypeId {
  return ReadOnlyPointerTo(
      unit, mir::LibraryTypeOf(unit.types, abi::LibraryDeclOf<Record>()));
}

//   {&Mid::bump_summary, nullptr}
//
// A view of the summary of what each of `bodies` accesses, in their order: the
// record this unit defines for the body, and nothing where it defines none or
// no body stands at the position. A call an implicit list follows through the
// table reaches a function of the scope the table is of, which this unit
// defines with its record; no list follows a method called on an object (LRM
// 9.2.2.2.1), so the entries of another unit's bodies are never read.
auto SummaryTable(
    const mir::CompilationUnit& unit,
    std::span<const std::optional<mir::CallableId>> bodies)
    -> mir::ConstantValue {
  const mir::TypeId record =
      mir::LibraryTypeOf(unit.types, abi::LibraryDeclOf<abi::AccessSummary>());
  const mir::TypeId pointer = ReadOnlyPointerTo(unit, record);
  std::vector<mir::ConstantValue> entries;
  entries.reserve(bodies.size());
  for (const std::optional<mir::CallableId> body : bodies) {
    const bool stated =
        body.has_value() &&
        unit.StaticDataDefinitionOf(mir::CallableAccesses{.callable = *body}) !=
            nullptr;
    entries.push_back(
        stated ? mir::ConstantValue{mir::StaticDataAddress(
                     unit, mir::CallableAccesses{.callable = *body})}
               : mir::NullConstant());
  }
  return mir::ViewOf(unit, pointer, std::move(entries));
}

// The address of `constant`, a constant of the unit.
auto AddressOf(const mir::CompilationUnit& unit, mir::ConstantId constant)
    -> mir::ConstantValue {
  return mir::AddressConstant(
      mir::ConstantRef{.constant = constant},
      unit.constants.Get(constant).type);
}

// `address` as a pointer the library reads, a null one where there is none.
auto AddressOrNull(const std::optional<mir::PointerValue>& address)
    -> mir::ConstantValue {
  return address.has_value() ? mir::ConstantValue{*address}
                             : mir::NullConstant();
}

// A table of `count` entries of the library's structure `Entry`, each the value
// `write` answers for its position: an array constant of the unit holding the
// entries, and a view of all of it.
template <typename Entry>
auto Table(
    const mir::CompilationUnit& unit, std::size_t count,
    const std::function<mir::ConstantValue(std::size_t)>& write)
    -> mir::ConstantValue {
  std::vector<mir::ConstantValue> entries;
  entries.reserve(count);
  for (std::size_t i = 0; i < count; ++i) {
    entries.push_back(write(i));
  }
  return mir::ViewOf(
      unit, mir::LibraryTypeOf(unit.types, abi::LibraryDeclOf<Entry>()),
      std::move(entries));
}

// A body answering a callback the library makes on an object, and the
// prototype of the entry the library enters it through, which hands it the
// object as the library does.
struct LibraryBody {
  mir::CallableId body;
  mir::TypeId prototype;
};

// The entry the library enters for `body`, named at its own prototype, which
// the member holding it declares as the library's; none where no body answers.
auto EntryOrNone(const std::optional<LibraryBody>& body) -> mir::ConstantValue {
  if (!body.has_value()) {
    return mir::NullConstant();
  }
  return mir::AddressConstant(
      mir::DispatchEntryRef{.method = body->body}, body->prototype);
}

// The callback answering each thing the library has a scope of the design
// hierarchy do, by the member of its record that holds it.
constexpr std::array kScopeCallbacks{
    std::pair{
        &abi::ScopeInfo::bind_child_ports,
        support::LibraryCallback::kScopeBindChildPorts},
    std::pair{
        &abi::ScopeInfo::resolve, support::LibraryCallback::kScopeResolve},
    std::pair{
        &abi::ScopeInfo::initialize,
        support::LibraryCallback::kScopeInitialize},
    std::pair{
        &abi::ScopeInfo::create_processes,
        support::LibraryCallback::kScopeCreateProcesses}};

// The callback answering each question `randomize()` asks of an object of a
// source class (LRM 18.6), by the member of its record that holds it: those
// handed the call's problem and where the call was written, the one handed
// the problem alone, and the hooks before and after.
constexpr std::array kRandomizationReportingAtTheCall{
    std::pair{
        &abi::ClassObjectInfo::rand_variables,
        support::LibraryCallback::kClassRandVariables},
    std::pair{
        &abi::ClassObjectInfo::rand_objects,
        support::LibraryCallback::kClassRandObjects}};
constexpr std::array kRandomizationConstrain{std::pair{
    &abi::ClassObjectInfo::constrain,
    support::LibraryCallback::kClassConstrain}};
constexpr std::array kRandomizationHooks{
    std::pair{
        &abi::ClassObjectInfo::pre_randomize,
        support::LibraryCallback::kClassPreRandomize},
    std::pair{
        &abi::ClassObjectInfo::post_randomize,
        support::LibraryCallback::kClassPostRandomize}};

// The callback answering a shallow copy of an object of a source class (LRM
// 8.12), by the member of its record that holds it.
constexpr std::array kClone{std::pair{
    &abi::ClassObjectInfo::clone, support::LibraryCallback::kClassClone}};

// The callback keeping what the properties a class's own bodies read the
// sampled value of hold before a time slot's first write of an object of it
// (LRM 16.5.1), by the member of its record that holds it.
constexpr std::array kKeepSampled{std::pair{
    &abi::ClassObjectInfo::keep_sampled,
    support::LibraryCallback::kClassKeepSampled}};

// The body answering each callback the library makes on an object of a class,
// where one does.
using LibraryBodies =
    std::map<support::LibraryCallback, std::optional<LibraryBody>>;

auto BodyFor(const LibraryBodies& bodies, support::LibraryCallback callback)
    -> const std::optional<LibraryBody>& {
  const auto found = bodies.find(callback);
  if (found == bodies.end()) {
    throw InternalError(
        "hir_to_mir: a definition names a callback whose body was never "
        "looked for -- please report this as a bug");
  }
  return found->second;
}

// Each member `answers` names of the record `record` composes, holding the
// entry of the body answering its callback.
template <typename Record, typename Answers>
void SetEntries(
    mir::LibraryRecordBuilder<Record>& record, const Answers& answers,
    const LibraryBodies& bodies) {
  for (const auto& [member, callback] : answers) {
    record.Set(member, EntryOrNone(BodyFor(bodies, callback)));
  }
}

// The member `at` of the record of the bodies reaching storage: the address of
// `body`, or none where none is given.
template <typename Member>
auto OperationEntry(
    const mir::CompilationUnit& unit, std::optional<mir::CallableId> body,
    Member abi::DataObjectOperations::* at) -> mir::ConstantValue {
  if (!body.has_value()) return mir::NullConstant();
  return mir::AddressConstant(
      mir::FunctionRef{.callable = *body},
      mir::LibraryRecordMemberType(unit, at));
}

//   {&settle, &read, &write, &force, &release, &subscribe}
//
// The bodies reaching storage of one type, which every data object of that
// type names, so a unit states them once.
auto DataObjectOperationsConstant(
    const mir::CompilationUnit& unit,
    const mir::DataObjectOperations& operations) -> mir::ConstantId {
  using abi::DataObjectOperations;
  mir::LibraryRecordBuilder<DataObjectOperations> record(unit);
  const auto code = [&]<typename Member>(
                        mir::CallableId body,
                        Member DataObjectOperations::* at) {
    record.Set(at, OperationEntry(unit, body, at));
  };
  code(operations.settle, &DataObjectOperations::settle);
  code(operations.read, &DataObjectOperations::read);
  code(operations.write, &DataObjectOperations::write);
  code(operations.force, &DataObjectOperations::force);
  code(operations.release, &DataObjectOperations::release);
  code(operations.subscribe, &DataObjectOperations::subscribe);
  return std::move(record).Intern();
}

//   {nullptr, &read, nullptr, nullptr, nullptr, nullptr}
//
// The same for a constant each object holds, which is read and nothing else.
auto ConstantOperationsConstant(
    const mir::CompilationUnit& unit, mir::CallableId read) -> mir::ConstantId {
  using abi::DataObjectOperations;
  mir::LibraryRecordBuilder<DataObjectOperations> record(unit);
  const auto none = [&]<typename Member>(Member DataObjectOperations::* at) {
    record.Set(at, OperationEntry(unit, std::nullopt, at));
  };
  none(&DataObjectOperations::settle);
  record.Set(
      &DataObjectOperations::read,
      OperationEntry(unit, read, &DataObjectOperations::read));
  none(&DataObjectOperations::write);
  none(&DataObjectOperations::force);
  none(&DataObjectOperations::release);
  none(&DataObjectOperations::subscribe);
  return std::move(record).Intern();
}

//   {nullptr, offsetof(Top, count)}   {&P::count, 0}
//
// Where `location` lies, as the record the library reads it from: a field's
// offset in each instance of its class, with no address, or a variable of the
// program's address, with no offset; neither where there is no location.
auto LocationRecord(
    const mir::CompilationUnit& unit,
    const std::optional<mir::StorageLocation>& location) -> mir::ConstantValue {
  using abi::StorageLocation;
  mir::ConstantValue address = mir::NullConstant();
  mir::ConstantValue offset = mir::NumberConstant(0);
  if (location.has_value()) {
    std::visit(
        Overloaded{
            [&](const mir::ClassFieldTarget& field) {
              offset = mir::ConstantValue{mir::OffsetOfValue{.member = field}};
            },
            [&](mir::StaticVariableId variable) {
              address = mir::AddressConstant(
                  mir::StaticVariableRef{.variable = variable},
                  mir::LibraryRecordMemberType(
                      unit, &StorageLocation::address));
            }},
        *location);
  }
  mir::LibraryRecordBuilder<StorageLocation> record(unit);
  record.Set(&StorageLocation::address, std::move(address));
  record.Set(&StorageLocation::offset, std::move(offset));
  return std::move(record).Build();
}

//   {"count", &blk, &typespec, kWire, 1, 0, 0, 0, 0, 0, kStored, &ops,
//    {nullptr, offsetof(Top, count)}, "", 0}
//   {"WIDTH", nullptr, &typespec, kWire, 0, kParameter, 1, 1, 0, 0, kBits,
//    nullptr, {nullptr, 0}, "1000", 0}
//
// `lexical` holds the record of each scope its scope builds nothing for, by
// its position.
auto DataObjectRecordConstant(
    const mir::CompilationUnit& unit, const mir::DescribedDataObject& object,
    std::span<const mir::ConstantId> lexical) -> mir::ConstantId {
  using abi::DataObjectRecord;
  mir::LibraryRecordBuilder<DataObjectRecord> record(unit);
  record.Set(&DataObjectRecord::name, Name(object.name));
  record.Set(
      &DataObjectRecord::enclosing,
      object.enclosing.has_value()
          ? AddressOf(unit, lexical[object.enclosing->value])
          : mir::NullConstant());
  record.Set(&DataObjectRecord::typespec, mir::ConstantValue{object.typespec});
  record.Set(
      &DataObjectRecord::net_type,
      mir::NumberConstant(
          static_cast<std::uint8_t>(
              object.net_type.value_or(support::NetType::kWire))));
  record.Set(
      &DataObjectRecord::has_net_type,
      mir::NumberConstant(object.net_type.has_value() ? 1 : 0));
  const support::DeclaredParameter parameter =
      object.parameter.value_or(support::DeclaredParameter{});
  record.Set(
      &DataObjectRecord::parameter,
      mir::NumberConstant(static_cast<std::uint8_t>(parameter.kind)));
  record.Set(
      &DataObjectRecord::has_parameter,
      mir::NumberConstant(object.parameter.has_value() ? 1 : 0));
  record.Set(
      &DataObjectRecord::range_from_value,
      mir::NumberConstant(parameter.range_from_value ? 1 : 0));
  record.Set(
      &DataObjectRecord::constant,
      mir::NumberConstant(object.constant ? 1 : 0));
  record.Set(
      &DataObjectRecord::reference,
      mir::NumberConstant(object.reference ? 1 : 0));
  // What the value's kind leaves unread: no bodies, no location, an empty text
  // and a real of 0.
  mir::ConstantValue operations = mir::NullConstant();
  std::optional<mir::StorageLocation> location;
  mir::ConstantValue fixed_text = Name("");
  double fixed_real = 0;
  const support::DataObjectValue kind = std::visit(
      Overloaded{
          [&](const mir::StoredValue& stored) {
            operations = AddressOf(
                unit, DataObjectOperationsConstant(unit, stored.operations));
            location = stored.location;
            return support::DataObjectValue::kStored;
          },
          [&](const mir::StoredConstant& stored) {
            operations =
                AddressOf(unit, ConstantOperationsConstant(unit, stored.read));
            location = stored.location;
            return support::DataObjectValue::kStored;
          },
          [&](const mir::FixedBits& bits) {
            fixed_text = Name(bits.binary_digits);
            return support::DataObjectValue::kBits;
          },
          [&](const mir::FixedReal& real) {
            fixed_real = real.value.value;
            return support::DataObjectValue::kReal;
          },
          [&](const mir::FixedText& text) {
            fixed_text = Name(text.text);
            return support::DataObjectValue::kText;
          },
          [](const mir::UnboundedValue&) {
            return support::DataObjectValue::kUnbounded;
          },
          [](const mir::NoValue&) { return support::DataObjectValue::kNone; }},
      object.value);
  record.Set(
      &DataObjectRecord::value,
      mir::NumberConstant(static_cast<std::uint8_t>(kind)));
  record.Set(&DataObjectRecord::operations, std::move(operations));
  record.Set(&DataObjectRecord::location, LocationRecord(unit, location));
  record.Set(&DataObjectRecord::fixed_text, std::move(fixed_text));
  record.Set(
      &DataObjectRecord::fixed_real,
      mir::ConstantValue{mir::FloatingValue{.value = fixed_real}});
  return std::move(record).Intern();
}

//   {"T", nullptr, &typespec, &default_typespec, 0}
//
// `lexical` holds the record of each scope its scope builds nothing for, by
// its position.
auto TypeParameterRecordConstant(
    const mir::CompilationUnit& unit, const mir::DescribedTypeParameter& type,
    std::span<const mir::ConstantId> lexical) -> mir::ConstantId {
  using abi::TypeParameterRecord;
  mir::LibraryRecordBuilder<TypeParameterRecord> record(unit);
  record.Set(&TypeParameterRecord::name, Name(type.name));
  record.Set(
      &TypeParameterRecord::enclosing,
      type.enclosing.has_value()
          ? AddressOf(unit, lexical[type.enclosing->value])
          : mir::NullConstant());
  record.Set(&TypeParameterRecord::typespec, AddressOrNull(type.typespec));
  record.Set(
      &TypeParameterRecord::default_typespec,
      AddressOrNull(type.default_typespec));
  record.Set(
      &TypeParameterRecord::local, mir::NumberConstant(type.local ? 1 : 0));
  return std::move(record).Intern();
}

//   {"f.N", 1}
auto DefParamRecordConstant(
    const mir::CompilationUnit& unit, const mir::DescribedDefParam& def_param)
    -> mir::ConstantId {
  using abi::DefParamRecord;
  mir::LibraryRecordBuilder<DefParamRecord> record(unit);
  record.Set(&DefParamRecord::target, Name(def_param.target));
  record.Set(
      &DefParamRecord::from_declaring,
      mir::NumberConstant(def_param.from_declaring ? 1 : 0));
  return std::move(record).Intern();
}

//   {&c_record, "N", nullptr, 1, 0}
auto ParamAssignRecordConstant(
    const mir::CompilationUnit& unit, const mir::DescribedParamAssign& assign)
    -> mir::ConstantId {
  using abi::ParamAssignRecord;
  mir::LibraryRecordBuilder<ParamAssignRecord> record(unit);
  record.Set(&ParamAssignRecord::instance, AddressOf(unit, assign.instance));
  record.Set(&ParamAssignRecord::parameter, Name(assign.parameter));
  std::visit(
      Overloaded{
          [&](const mir::AssignedExpression&) {
            record.Set(&ParamAssignRecord::type, mir::NullConstant());
            record.Set(
                &ParamAssignRecord::assigns_type, mir::NumberConstant(0));
          },
          [&](const mir::AssignedType& type) {
            record.Set(&ParamAssignRecord::type, AddressOrNull(type.typespec));
            record.Set(
                &ParamAssignRecord::assigns_type, mir::NumberConstant(1));
          }},
      assign.assigned);
  record.Set(
      &ParamAssignRecord::by_name, mir::NumberConstant(assign.by_name ? 1 : 0));
  return std::move(record).Intern();
}

//   {"blk", &enclosing, 3, kBegin, 1, {nullptr, offsetof(Top, blk_target)}}
//
// The scope at `position` among those its scope builds nothing for, inside the
// one whose record is `enclosing`.
auto LexicalScopeRecordConstant(
    const mir::CompilationUnit& unit, const mir::LexicalScope& scope,
    std::optional<mir::ConstantId> enclosing, std::uint32_t position)
    -> mir::ConstantId {
  using abi::LexicalScopeRecord;
  mir::LibraryRecordBuilder<LexicalScopeRecord> record(unit);
  record.Set(&LexicalScopeRecord::name, Name(scope.name.value_or("")));
  record.Set(
      &LexicalScopeRecord::enclosing, enclosing.has_value()
                                          ? AddressOf(unit, *enclosing)
                                          : mir::NullConstant());
  record.Set(&LexicalScopeRecord::position, mir::NumberConstant(position));
  record.Set(
      &LexicalScopeRecord::kind,
      mir::NumberConstant(static_cast<std::uint8_t>(scope.kind)));
  record.Set(
      &LexicalScopeRecord::has_target,
      mir::NumberConstant(scope.disable_target.has_value() ? 1 : 0));
  record.Set(
      &LexicalScopeRecord::target, LocationRecord(unit, scope.disable_target));
  return std::move(record).Intern();
}

//   {"a", 2, kInput}
//
// The port `port`, connecting the object at `connects` among those its scope
// describes.
auto DescribedPortConstant(
    const mir::CompilationUnit& unit, const support::DescribedPort& port,
    std::uint32_t connects) -> mir::ConstantId {
  using abi::DescribedPort;
  mir::LibraryRecordBuilder<DescribedPort> record(unit);
  record.Set(&DescribedPort::name, Name(port.name));
  record.Set(&DescribedPort::connects, mir::NumberConstant(connects));
  record.Set(
      &DescribedPort::direction,
      mir::NumberConstant(static_cast<std::uint8_t>(port.direction)));
  return std::move(record).Intern();
}

// The record of each port of a scope, in the order the declaration gives the
// ports (LRM 21.7.4.2), each naming the position of the object it connects
// among those `scope_declarations` describes.
auto DescribedPortRecords(
    const mir::CompilationUnit& unit,
    const mir::ScopeDeclarations& scope_declarations)
    -> std::vector<mir::ConstantId> {
  std::vector<std::pair<std::uint32_t, mir::ConstantId>> ports;
  for (std::size_t at = 0; at < scope_declarations.data_objects.size(); ++at) {
    for (const support::DescribedPort& port :
         scope_declarations.data_objects[at].ports) {
      ports.emplace_back(
          port.position,
          DescribedPortConstant(unit, port, static_cast<std::uint32_t>(at)));
    }
  }
  std::ranges::sort(
      ports, {}, &std::pair<std::uint32_t, mir::ConstantId>::first);
  std::vector<mir::ConstantId> records;
  records.reserve(ports.size());
  for (const auto& port : ports) {
    records.push_back(port.second);
  }
  return records;
}

// What a scope states of itself, as the record the library reads it from: the
// address of the record of its definition, and a view of the addresses of the
// records of the scopes it declares, of each family, of the data objects it
// declares, of the ports connecting them, of its type parameters, of its
// defparams and of the parameters its instantiations assign, and the name and
// the entry of each export it declares.
auto ScopeDeclarationsRecord(
    const mir::CompilationUnit& unit,
    const mir::ScopeDeclarations& scope_declarations)
    -> mir::LibraryRecordBuilder<abi::ScopeDeclarations> {
  using abi::ScopeDeclarations;
  const auto addresses_of = [&](std::span<const mir::ConstantId> records) {
    std::vector<mir::ConstantValue> addresses;
    addresses.reserve(records.size());
    for (const mir::ConstantId record : records) {
      addresses.push_back(AddressOf(unit, record));
    }
    return addresses;
  };
  mir::LibraryRecordBuilder<ScopeDeclarations> record(unit);
  record.Set(
      &ScopeDeclarations::definition,
      AddressOf(unit, scope_declarations.definition));
  record.Set(
      &ScopeDeclarations::elaborated,
      mir::ViewOf(
          unit, RecordPointerType<abi::ElaboratedScopeRecord>(unit),
          addresses_of(scope_declarations.elaborated)));
  // A scope's enclosing one comes before it, so its record is stated first.
  std::vector<mir::ConstantId> lexical;
  lexical.reserve(scope_declarations.lexical.size());
  for (const mir::LexicalScope& scope : scope_declarations.lexical) {
    lexical.push_back(LexicalScopeRecordConstant(
        unit, scope,
        scope.enclosing.transform(
            [&](mir::LexicalScopeOrdinal at) { return lexical.at(at.value); }),
        static_cast<std::uint32_t>(lexical.size())));
  }
  record.Set(
      &ScopeDeclarations::lexical,
      mir::ViewOf(
          unit, RecordPointerType<abi::LexicalScopeRecord>(unit),
          addresses_of(lexical)));
  // The record `constant` states for each of `described`, in order.
  const auto records_of = [](const auto& described, const auto& constant) {
    std::vector<mir::ConstantId> records;
    records.reserve(described.size());
    for (const auto& each : described) records.push_back(constant(each));
    return records;
  };
  record.Set(
      &ScopeDeclarations::data_objects,
      mir::ViewOf(
          unit, RecordPointerType<abi::DataObjectRecord>(unit),
          addresses_of(records_of(
              scope_declarations.data_objects,
              [&](const mir::DescribedDataObject& object) {
                return DataObjectRecordConstant(unit, object, lexical);
              }))));
  record.Set(
      &ScopeDeclarations::ports,
      mir::ViewOf(
          unit, RecordPointerType<abi::DescribedPort>(unit),
          addresses_of(DescribedPortRecords(unit, scope_declarations))));
  record.Set(
      &ScopeDeclarations::type_parameters,
      mir::ViewOf(
          unit, RecordPointerType<abi::TypeParameterRecord>(unit),
          addresses_of(records_of(
              scope_declarations.type_parameters,
              [&](const mir::DescribedTypeParameter& type) {
                return TypeParameterRecordConstant(unit, type, lexical);
              }))));
  record.Set(
      &ScopeDeclarations::def_params,
      mir::ViewOf(
          unit, RecordPointerType<abi::DefParamRecord>(unit),
          addresses_of(records_of(
              scope_declarations.def_params,
              [&](const mir::DescribedDefParam& def_param) {
                return DefParamRecordConstant(unit, def_param);
              }))));
  record.Set(
      &ScopeDeclarations::param_assigns,
      mir::ViewOf(
          unit, RecordPointerType<abi::ParamAssignRecord>(unit),
          addresses_of(records_of(
              scope_declarations.param_assigns,
              [&](const mir::DescribedParamAssign& assign) {
                return ParamAssignRecordConstant(unit, assign);
              }))));
  record.Set(
      &ScopeDeclarations::exports,
      Table<abi::ScopeCallable>(
          unit, scope_declarations.exports.size(), [&](std::size_t i) {
            using abi::ScopeCallable;
            const mir::NamedCallable& exported = scope_declarations.exports[i];
            mir::LibraryRecordBuilder<ScopeCallable> callable(unit);
            callable.Set(&ScopeCallable::name, Name(exported.name));
            callable.Set(&ScopeCallable::entry, Function(unit, exported.body));
            return std::move(callable).Build();
          }));
  return record;
}

// What a class of the design hierarchy states of its instances, as a constant
// of the unit, and its address: what they state of themselves, then the body of
// each of its phases.
auto ScopeInfoAddress(
    const mir::CompilationUnit& unit, const mir::Class& cls,
    const LibraryBodies& bodies) -> mir::ConstantValue {
  using abi::ScopeInfo;
  mir::LibraryRecordBuilder<ScopeInfo> info(unit);
  info.Set(
      &ScopeInfo::scope_declarations,
      ScopeDeclarationsRecord(unit, *cls.scope_declarations).Build());
  SetEntries(info, kScopeCallbacks, bodies);
  return AddressOf(unit, std::move(info).Intern());
}

// What the body the class `cls`, whose objects dispatch on `dispatch`, gives
// each method that the class it extends introduces accesses, in the order that
// class introduces them.
auto IntroducedSummaries(
    const mir::CompilationUnit& unit, const mir::Class& cls,
    const std::vector<mir::DispatchedBehavior>& dispatch)
    -> mir::ConstantValue {
  std::vector<std::optional<mir::CallableId>> bodies;
  if (const std::optional<mir::ClassId> base = mir::DeclaredBase(cls)) {
    for (const mir::DispatchedBehavior& dispatched : dispatch) {
      if (mir::DeclaringClassOf(unit, dispatched.behavior.introduced_by) ==
          *base) {
        bodies.push_back(dispatched.answered_by);
      }
    }
  }
  return SummaryTable(unit, bodies);
}

// What a definition record states of a definition of one form: its kind, and
// each directive in force where it was written that a definition of the form
// has, a record's own value standing for one it does not have. A class
// lowered alone and a text of the tool's are no scope of the run, so no record
// is made of them.
struct RecordedDefinition {
  support::DefinitionKind kind = support::DefinitionKind::kModule;
  support::DefaultNetType default_net_type = support::DefaultNetType::kWire;
  support::UnconnectedDrive unconnected_drive =
      support::UnconnectedDrive::kNone;
  bool celldefine = false;
  bool automatic = false;
};

auto RecordedDefinitionOf(const hir::DefinitionForm& form)
    -> RecordedDefinition {
  return std::visit(
      Overloaded{
          [](const hir::DesignElementDefinition& element) {
            return RecordedDefinition{
                .kind = hir::DefinitionKindOf(element.kind),
                .default_net_type = element.default_net_type,
                .unconnected_drive = element.unconnected_drive,
                .celldefine = element.celldefine,
                .automatic = element.automatic};
          },
          [](const hir::PackageDefinition& package) {
            return RecordedDefinition{
                .kind = support::DefinitionKind::kPackage,
                .default_net_type = package.default_net_type,
                .automatic = package.automatic};
          },
          [](const hir::CompilationUnitScope&) {
            return RecordedDefinition{
                .kind = support::DefinitionKind::kCompilationUnit};
          },
          [](const hir::DesignRoot&) {
            return RecordedDefinition{
                .kind = support::DefinitionKind::kDesignRoot};
          },
          [](const hir::ClassSpecialization&) -> RecordedDefinition {
            throw InternalError(
                "RecordedDefinitionOf: a class lowered alone is no scope of "
                "the run");
          },
          [](const hir::ToolText&) -> RecordedDefinition {
            throw InternalError(
                "RecordedDefinitionOf: a text of the tool's is no scope of "
                "the run");
          }},
      form);
}

// What one typespec record states beyond its name and its width, whatever kind
// of type it describes; every field a kind does not state is the record's empty
// value.
struct TypespecFields {
  support::TypespecKind kind = support::TypespecKind::kLogic;
  bool is_signed = false;
  std::optional<support::Range> range;
  std::optional<mir::PointerValue> element;
  std::optional<mir::PointerValue> index;
  std::optional<mir::PointerValue> base;
  std::optional<mir::ConstantId> enumeration;
  std::vector<mir::ConstantId> members;
  bool tagged = false;
  bool soft = false;
};

// The typedef a typespec is named by, if any, and the typespec of the type it
// aliases where that is named too (LRM 37.25).
struct TypespecName {
  std::optional<std::string_view> name;
  std::optional<mir::PointerValue> alias;
};

//   {"byte_t", nullptr, nullptr, &logic, nullptr, nullptr, {}, 7, 0, 8,
//    kLogic, 1, 0, 0, 0}
auto TypespecRecord(
    const mir::CompilationUnit& unit, const TypespecName& named,
    std::uint32_t width, const TypespecFields& fields) -> mir::ConstantValue {
  using abi::Typespec;
  const support::Range bounds =
      fields.range.value_or(support::Range{.left = 0, .right = 0});
  std::vector<mir::ConstantValue> members;
  members.reserve(fields.members.size());
  for (const mir::ConstantId member : fields.members) {
    members.push_back(AddressOf(unit, member));
  }
  mir::LibraryRecordBuilder<Typespec> record(unit);
  record.Set(&Typespec::name, Name(named.name.value_or("")));
  record.Set(&Typespec::alias, AddressOrNull(named.alias));
  record.Set(&Typespec::base, AddressOrNull(fields.base));
  record.Set(&Typespec::element, AddressOrNull(fields.element));
  record.Set(&Typespec::index, AddressOrNull(fields.index));
  record.Set(
      &Typespec::enumeration, fields.enumeration.has_value()
                                  ? AddressOf(unit, *fields.enumeration)
                                  : mir::NullConstant());
  record.Set(
      &Typespec::members,
      mir::ViewOf(
          unit, RecordPointerType<abi::TypespecMember>(unit),
          std::move(members)));
  record.Set(&Typespec::left, mir::NumberConstant(bounds.left));
  record.Set(&Typespec::right, mir::NumberConstant(bounds.right));
  record.Set(&Typespec::width, mir::NumberConstant(width));
  record.Set(
      &Typespec::kind,
      mir::NumberConstant(static_cast<std::uint8_t>(fields.kind)));
  record.Set(
      &Typespec::has_range,
      mir::NumberConstant(fields.range.has_value() ? 1 : 0));
  record.Set(
      &Typespec::is_signed, mir::NumberConstant(fields.is_signed ? 1 : 0));
  record.Set(&Typespec::tagged, mir::NumberConstant(fields.tagged ? 1 : 0));
  record.Set(&Typespec::soft, mir::NumberConstant(fields.soft ? 1 : 0));
  return std::move(record).Build();
}

auto TypespecKindOf(hir::IntegerKeyword keyword) -> support::TypespecKind {
  switch (keyword) {
    case hir::IntegerKeyword::kInt:
      return support::TypespecKind::kInt;
    case hir::IntegerKeyword::kShortInt:
      return support::TypespecKind::kShortInt;
    case hir::IntegerKeyword::kLongInt:
      return support::TypespecKind::kLongInt;
    case hir::IntegerKeyword::kByte:
      return support::TypespecKind::kByte;
    case hir::IntegerKeyword::kInteger:
      return support::TypespecKind::kInteger;
    case hir::IntegerKeyword::kTime:
      return support::TypespecKind::kTime;
  }
  throw InternalError("TypespecKindOf: unknown integer keyword");
}

// How wide a value of a predefined integer type is (LRM 6.11 Table 6-8).
auto IntegerWidthOf(hir::IntegerKeyword keyword) -> std::uint32_t {
  switch (keyword) {
    case hir::IntegerKeyword::kByte:
      return 8;
    case hir::IntegerKeyword::kShortInt:
      return 16;
    case hir::IntegerKeyword::kInt:
    case hir::IntegerKeyword::kInteger:
      return 32;
    case hir::IntegerKeyword::kLongInt:
    case hir::IntegerKeyword::kTime:
      return 64;
  }
  throw InternalError("IntegerWidthOf: unknown integer keyword");
}

auto TypespecKindOf(hir::BitKeyword keyword) -> support::TypespecKind {
  switch (keyword) {
    case hir::BitKeyword::kBit:
      return support::TypespecKind::kBit;
    case hir::BitKeyword::kLogic:
      return support::TypespecKind::kLogic;
  }
  throw InternalError("TypespecKindOf: unknown bit keyword");
}

auto TypespecKindOf(hir::PlainKind kind) -> support::TypespecKind {
  switch (kind) {
    case hir::PlainKind::kReal:
      return support::TypespecKind::kReal;
    case hir::PlainKind::kShortReal:
      return support::TypespecKind::kShortReal;
    case hir::PlainKind::kRealtime:
      return support::TypespecKind::kRealtime;
    case hir::PlainKind::kEvent:
      return support::TypespecKind::kEvent;
    case hir::PlainKind::kString:
      return support::TypespecKind::kString;
    case hir::PlainKind::kChandle:
      return support::TypespecKind::kChandle;
    case hir::PlainKind::kVirtualInterface:
      return support::TypespecKind::kVirtualInterface;
  }
  throw InternalError("TypespecKindOf: unknown plain kind");
}

// Builds the records of the typespecs of one unit.
class TypespecRecords {
 public:
  TypespecRecords(
      mir::CompilationUnit& unit, const hir::CompilationUnit& hir,
      const std::function<mir::TypeId(hir::TypeId)>& translate)
      : unit_(&unit), hir_(&hir), translate_(&translate) {
  }

  // The address of the record of typespec `id`. A typedef's is the static
  // datum of the unit declaring it, which that unit defines and every other
  // names without building it (LRM 37.10, 37.11); any other is a constant of
  // this unit. A typespec reached again -- members of one type -- is the record
  // it was the first time, so building one costs the typespec's edges, never
  // its parts' number.
  auto Of(hir::TypespecId id) -> mir::PointerValue {
    if (const auto found = built_.find(id); found != built_.end()) {
      return found->second;
    }
    const mir::PointerValue address = Build(id);
    built_.emplace(id, address);
    return address;
  }

 private:
  auto Build(hir::TypespecId id) -> mir::PointerValue {
    const auto* named = std::get_if<hir::TypedefTypespec>(&Data(id));
    if (named == nullptr || IsOfOneSpecialization(named->declaration)) {
      return mir::PointerValue{
          .to =
              mir::ConstantRef{
                  .constant = unit_->constants.Intern(
                      mir::ConstantDecl{
                          .type = RecordType(), .value = Record(id)})},
          .type = RecordType()};
    }
    const mir::StaticDataKey key = mir::TypedefTypespec{
        .declaration = mir::TypeDeclarationRef{
            .unit_name = named->declaration.unit_name,
            .path = named->declaration.path}};
    if (hir_->Declares(named->declaration) &&
        unit_->StaticDataDefinitionOf(key) == nullptr) {
      unit_->DefineStaticData(key, Record(id));
    }
    return mir::StaticDataAddress(*unit_, key);
  }

  // Whether `declaration` is one of the specializations of a unit several are
  // (LRM 8.25). Each declares a typedef of its own there, while the unit and
  // the path name one for them all.
  [[nodiscard]] auto IsOfOneSpecialization(
      const hir::TypeDeclarationRef& declaration) const -> bool {
    if (hir_->Declares(declaration)) {
      return !std::holds_alternative<std::monostate>(hir_->code_of);
    }
    return !std::holds_alternative<std::monostate>(declaration.specialization);
  }

  [[nodiscard]] auto RecordType() const -> mir::TypeId {
    return mir::LibraryTypeOf(unit_->types, support::LibraryDecl::kTypespec);
  }

  auto Record(hir::TypespecId id) -> mir::ConstantValue {
    return TypespecRecord(*unit_, NameOf(id), WidthOf(id), FieldsOf(id));
  }

  [[nodiscard]] auto Data(hir::TypespecId id) const
      -> const hir::TypespecData& {
    return hir_->typespecs.Get(id).data;
  }

  // The name a typespec is reported under and the typespec it aliases: a
  // typedef's (LRM 37.25 details 1, 6) and a class's (LRM 37.32 detail 4).
  auto NameOf(hir::TypespecId id) -> TypespecName {
    const auto none = [](const auto&) {
      return TypespecName{.name = std::nullopt, .alias = std::nullopt};
    };
    return std::visit(
        Overloaded{
            [&](const hir::TypedefTypespec& named) {
              return TypespecName{
                  .name = std::string_view{named.name},
                  .alias = named.aliases ? std::optional(Of(named.names))
                                         : std::nullopt};
            },
            [](const hir::ClassTypespec& cls) {
              return TypespecName{
                  .name = std::string_view{cls.name}, .alias = std::nullopt};
            },
            [&](const hir::IntegerTypespec& t) { return none(t); },
            [&](const hir::BitTypespec& t) { return none(t); },
            [&](const hir::PackedArrayTypespec& t) { return none(t); },
            [&](const hir::PackedStructTypespec& t) { return none(t); },
            [&](const hir::PackedUnionTypespec& t) { return none(t); },
            [&](const hir::EnumTypespec& t) { return none(t); },
            [&](const hir::PlainTypespec& t) { return none(t); },
            [&](const hir::UnpackedAggregateTypespec& t) { return none(t); },
            [&](const hir::FixedArrayTypespec& t) { return none(t); },
            [&](const hir::DynamicArrayTypespec& t) { return none(t); },
            [&](const hir::QueueTypespec& t) { return none(t); },
            [&](const hir::AssociativeArrayTypespec& t) { return none(t); }},
        Data(id));
  }

  // The integral value a packed structure or union, or an enumeration, of type
  // `type` is.
  [[nodiscard]] auto IntegralOf(hir::TypeId type) const
      -> const mir::IntegralType& {
    return unit_->types.Get((*translate_)(type)).Integral();
  }

  // How wide a value of a packed typespec is, zero for any other: a predefined
  // integer type's keyword fixes it, a bit is one, a packed array is its
  // elements together, a packed structure, a union or an enumeration is as its
  // type projects it, and a typedef the type it names.
  [[nodiscard]] auto WidthOf(hir::TypespecId id) const -> std::uint32_t {
    const auto unpacked = [](const auto&) -> std::uint32_t { return 0; };
    const auto projected = [&](hir::TypeId type) {
      return static_cast<std::uint32_t>(IntegralOf(type).bit_width);
    };
    return std::visit(
        Overloaded{
            [](const hir::IntegerTypespec& integer) {
              return IntegerWidthOf(integer.keyword);
            },
            [](const hir::BitTypespec&) -> std::uint32_t { return 1; },
            [&](const hir::PackedArrayTypespec& array) {
              const std::int64_t span = array.range.left - array.range.right;
              const auto count =
                  static_cast<std::uint32_t>((span < 0 ? -span : span) + 1);
              return count * WidthOf(array.element);
            },
            [&](const hir::PackedStructTypespec& aggregate) {
              return projected(aggregate.type);
            },
            [&](const hir::PackedUnionTypespec& aggregate) {
              return projected(aggregate.type);
            },
            [&](const hir::EnumTypespec& enumeration) {
              return projected(enumeration.enumeration);
            },
            [&](const hir::TypedefTypespec& named) {
              return WidthOf(named.names);
            },
            [&](const hir::PlainTypespec& t) { return unpacked(t); },
            [&](const hir::ClassTypespec& t) { return unpacked(t); },
            [&](const hir::UnpackedAggregateTypespec& t) {
              return unpacked(t);
            },
            [&](const hir::FixedArrayTypespec& t) { return unpacked(t); },
            [&](const hir::DynamicArrayTypespec& t) { return unpacked(t); },
            [&](const hir::QueueTypespec& t) { return unpacked(t); },
            [&](const hir::AssociativeArrayTypespec& t) {
              return unpacked(t);
            }},
        Data(id));
  }

  // The kind a packed array is reported as (LRM 37.17, 37.18): the bit or
  // logic type a vector of single bits is built of, through every dimension,
  // and a packed array where what its dimensions hold is a structure, a union
  // or an enumeration.
  [[nodiscard]] auto ArrayKindOf(hir::TypespecId element) const
      -> support::TypespecKind {
    const auto other = [](const auto&) {
      return support::TypespecKind::kPackedArray;
    };
    return std::visit(
        Overloaded{
            [](const hir::BitTypespec& bit) {
              return TypespecKindOf(bit.keyword);
            },
            [&](const hir::PackedArrayTypespec& array) {
              return ArrayKindOf(array.element);
            },
            [&](const hir::TypedefTypespec& named) {
              return ArrayKindOf(named.names);
            },
            [&](const hir::IntegerTypespec& t) { return other(t); },
            [&](const hir::PackedStructTypespec& t) { return other(t); },
            [&](const hir::PackedUnionTypespec& t) { return other(t); },
            [&](const hir::EnumTypespec& t) { return other(t); },
            [&](const hir::PlainTypespec& t) { return other(t); },
            [&](const hir::ClassTypespec& t) { return other(t); },
            [&](const hir::UnpackedAggregateTypespec& t) { return other(t); },
            [&](const hir::FixedArrayTypespec& t) { return other(t); },
            [&](const hir::DynamicArrayTypespec& t) { return other(t); },
            [&](const hir::QueueTypespec& t) { return other(t); },
            [&](const hir::AssociativeArrayTypespec& t) { return other(t); }},
        Data(element));
  }

  auto Member(const hir::TypedName& member, support::RandomQualifier random)
      -> mir::ConstantId {
    mir::LibraryRecordBuilder<abi::TypespecMember> record(*unit_);
    record.Set(&abi::TypespecMember::name, Name(member.name));
    record.Set(
        &abi::TypespecMember::typespec,
        mir::ConstantValue{Of(member.typespec)});
    record.Set(
        &abi::TypespecMember::random,
        mir::NumberConstant(static_cast<std::uint8_t>(random)));
    return std::move(record).Intern();
  }

  // The members of a packed structure or union, none of which is declared
  // random (LRM 18.4).
  auto MembersOf(const std::vector<hir::TypedName>& written)
      -> std::vector<mir::ConstantId> {
    std::vector<mir::ConstantId> members;
    members.reserve(written.size());
    for (const hir::TypedName& member : written) {
      members.push_back(Member(member, support::RandomQualifier::kNone));
    }
    return members;
  }

  // The members of an unpacked structure or union, each declared random as the
  // field of its type at its position is.
  auto MembersOf(
      const std::vector<hir::UnpackedAggregateField>& fields,
      const std::vector<hir::TypedName>& written)
      -> std::vector<mir::ConstantId> {
    if (fields.size() != written.size()) {
      throw InternalError(
          "TypespecRecords: a structure's or a union's typespec writes another "
          "number of members than its type declares -- please report this as "
          "a bug");
    }
    std::vector<mir::ConstantId> members;
    members.reserve(written.size());
    for (std::size_t at = 0; at < written.size(); ++at) {
      members.push_back(Member(written[at], fields[at].random));
    }
    return members;
  }

  auto FieldsOf(hir::TypespecId id) -> TypespecFields {
    const auto plain = [](support::TypespecKind kind) {
      return TypespecFields{
          .kind = kind,
          .is_signed = false,
          .range = std::nullopt,
          .element = std::nullopt,
          .index = std::nullopt,
          .base = std::nullopt,
          .enumeration = std::nullopt,
          .members = {},
          .tagged = false,
          .soft = false};
    };
    return std::visit(
        Overloaded{
            [&](const hir::IntegerTypespec& integer) {
              TypespecFields built = plain(TypespecKindOf(integer.keyword));
              built.is_signed = integer.is_signed;
              return built;
            },
            [&](const hir::BitTypespec& bit) {
              TypespecFields built = plain(TypespecKindOf(bit.keyword));
              built.is_signed = bit.is_signed;
              return built;
            },
            [&](const hir::PackedArrayTypespec& array) {
              TypespecFields built = plain(ArrayKindOf(array.element));
              built.is_signed = array.is_signed;
              built.range = array.range;
              built.element = Of(array.element);
              return built;
            },
            [&](const hir::PackedStructTypespec& aggregate) {
              TypespecFields built =
                  plain(support::TypespecKind::kPackedStruct);
              built.is_signed = aggregate.is_signed;
              built.members = MembersOf(aggregate.members);
              return built;
            },
            [&](const hir::PackedUnionTypespec& aggregate) {
              TypespecFields built = plain(support::TypespecKind::kPackedUnion);
              built.is_signed = aggregate.is_signed;
              built.members = MembersOf(aggregate.members);
              built.tagged = hir_->types.Get(aggregate.type)
                                 .Get<hir::PackedUnionType>()
                                 .tagged;
              built.soft = aggregate.soft;
              return built;
            },
            [&](const hir::EnumTypespec& enumeration) {
              TypespecFields built = plain(support::TypespecKind::kEnum);
              built.is_signed =
                  IntegralOf(enumeration.enumeration).signedness ==
                  mir::Signedness::kSigned;
              built.base = Of(enumeration.base);
              built.enumeration = mir::EnumMemberTableConstant(
                  *unit_, (*translate_)(enumeration.enumeration));
              return built;
            },
            [&](const hir::PlainTypespec& kind) {
              return plain(TypespecKindOf(kind.kind));
            },
            [&](const hir::ClassTypespec&) {
              return plain(support::TypespecKind::kClass);
            },
            [&](const hir::UnpackedAggregateTypespec& aggregate) {
              const hir::Type& type = hir_->types.Get(aggregate.type);
              if (const auto* structure = type.As<hir::UnpackedStructType>()) {
                TypespecFields built =
                    plain(support::TypespecKind::kUnpackedStruct);
                built.members = MembersOf(
                    hir_->DefinitionOf(*structure).fields, aggregate.members);
                return built;
              }
              const auto& definition =
                  hir_->DefinitionOf(type.Get<hir::UnpackedUnionType>());
              TypespecFields built =
                  plain(support::TypespecKind::kUnpackedUnion);
              built.members = MembersOf(definition.fields, aggregate.members);
              built.tagged = definition.tagged;
              return built;
            },
            [&](const hir::FixedArrayTypespec& array) {
              TypespecFields built = plain(support::TypespecKind::kFixedArray);
              built.range = array.range;
              built.element = Of(array.element);
              return built;
            },
            [&](const hir::DynamicArrayTypespec& array) {
              TypespecFields built =
                  plain(support::TypespecKind::kDynamicArray);
              built.element = Of(array.element);
              return built;
            },
            [&](const hir::QueueTypespec& queue) {
              TypespecFields built = plain(support::TypespecKind::kQueue);
              built.element = Of(queue.element);
              return built;
            },
            [&](const hir::AssociativeArrayTypespec& array) {
              TypespecFields built =
                  plain(support::TypespecKind::kAssociativeArray);
              built.element = Of(array.element);
              built.index = array.index.transform(
                  [&](hir::TypespecId index) { return Of(index); });
              return built;
            },
            [&](const hir::TypedefTypespec& named) {
              return FieldsOf(named.names);
            }},
        Data(id));
  }

  mir::CompilationUnit* unit_;
  const hir::CompilationUnit* hir_;
  const std::function<mir::TypeId(hir::TypeId)>* translate_;
  std::map<hir::TypespecId, mir::PointerValue> built_;
};

}  // namespace

auto TypespecAddress(
    mir::CompilationUnit& unit, const hir::CompilationUnit& hir,
    hir::TypespecId id,
    const std::function<mir::TypeId(hir::TypeId)>& translate)
    -> mir::PointerValue {
  return TypespecRecords(unit, hir, translate).Of(id);
}

void DefineDeclaredTypedefs(
    mir::CompilationUnit& unit, const hir::CompilationUnit& hir,
    const std::function<mir::TypeId(hir::TypeId)>& translate) {
  if (!std::holds_alternative<std::monostate>(hir.code_of)) return;
  TypespecRecords records(unit, hir, translate);
  for (const hir::TypespecId typedef_typespec : hir.declared_typedefs) {
    records.Of(typedef_typespec);
  }
}

//   {"Top", "work", "Top", -9, -12, 1, kModule, kWire, kNone, 0, 0}
auto DefinitionRecordConstant(
    const mir::CompilationUnit& unit, const hir::CompilationUnit& hir)
    -> mir::ConstantId {
  using abi::DefinitionRecord;
  const hir::UnitDefinition& definition = hir.definition;
  const TimeResolution& time = hir.root_scope.time_resolution;
  mir::LibraryRecordBuilder<DefinitionRecord> record(unit);
  record.Set(&DefinitionRecord::name, Name(definition.name));
  record.Set(&DefinitionRecord::library, Name(definition.library));
  record.Set(&DefinitionRecord::cell, Name(definition.cell));
  record.Set(
      &DefinitionRecord::time_unit_power, mir::NumberConstant(time.unit_power));
  record.Set(
      &DefinitionRecord::time_precision_power,
      mir::NumberConstant(time.precision_power));
  record.Set(
      &DefinitionRecord::time_stated,
      mir::NumberConstant(hir.root_scope.time_resolution_stated ? 1 : 0));
  const RecordedDefinition recorded = RecordedDefinitionOf(definition.form);
  record.Set(
      &DefinitionRecord::kind,
      mir::NumberConstant(static_cast<std::uint8_t>(recorded.kind)));
  record.Set(
      &DefinitionRecord::default_net_type,
      mir::NumberConstant(
          static_cast<std::uint8_t>(recorded.default_net_type)));
  record.Set(
      &DefinitionRecord::unconnected_drive,
      mir::NumberConstant(
          static_cast<std::uint8_t>(recorded.unconnected_drive)));
  record.Set(
      &DefinitionRecord::celldefine,
      mir::NumberConstant(recorded.celldefine ? 1 : 0));
  record.Set(
      &DefinitionRecord::automatic,
      mir::NumberConstant(recorded.automatic ? 1 : 0));
  return std::move(record).Intern();
}

void DefineNamespaceDeclarations(mir::CompilationUnit& unit) {
  const mir::BroughtUpNamespace* brought_up = mir::BroughtUpNamespaceOf(unit);
  if (brought_up == nullptr || !brought_up->scope_declarations.has_value()) {
    throw InternalError(
        "hir_to_mir: a unit that is no object of the run is asked what it "
        "states of itself -- please report this as a bug");
  }
  unit.DefineStaticData(
      mir::NamespaceDeclarations{.unit_name = unit.name},
      ScopeDeclarationsRecord(unit, *brought_up->scope_declarations).Build());
}

auto BuildNamespaceDeclarationsRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::string namespace_name) -> mir::ExprId {
  return mir::BuildDataAddress(
      unit,
      mir::StaticDataAddress(
          unit,
          mir::NamespaceDeclarations{.unit_name = std::move(namespace_name)}),
      block);
}

//   {"u", kModuleArray, 0}
auto ElaboratedScopeRecordConstant(
    const mir::CompilationUnit& unit, support::ElaboratedScopeKind kind,
    const std::string& name, bool implicitly_named) -> mir::ConstantId {
  using abi::ElaboratedScopeRecord;
  mir::LibraryRecordBuilder<ElaboratedScopeRecord> record(unit);
  record.Set(&ElaboratedScopeRecord::name, Name(name));
  record.Set(
      &ElaboratedScopeRecord::kind,
      mir::NumberConstant(static_cast<std::uint8_t>(kind)));
  record.Set(
      &ElaboratedScopeRecord::implicitly_named,
      mir::NumberConstant(implicitly_named ? 1 : 0));
  return std::move(record).Intern();
}

namespace {

// One body of a compiled unit, named by both: the unit, which is what it
// publishes and what every referrer names, and the body it is compiled to,
// which is what an object is made of. Both names are held by the record of the
// lowering they are read from.
struct BodyRef {
  std::string_view unit;
  std::string_view body;

  auto operator==(const BodyRef&) const -> bool = default;
};

// The object entry of the body `made` names, or the entry it publishes for its
// block body `built`, named at the type `entry` its unit declared it with,
// which a table holds at the prototype it holds every entry at.
//
//   (Erased)&Child::sv_create
auto ObjectEntry(
    const BodyRef& made, std::optional<mir::BlockBodyOrdinal> built,
    mir::TypeId entry) -> mir::ConstantValue {
  return mir::AddressConstant(
      mir::ExternalObjectEntryRef{
          .unit_name = std::string{made.unit},
          .body_name = std::string{made.body},
          .object = built.has_value() ? mir::ObjectOfBody{*built}
                                      : mir::ObjectOfBody{mir::RootObject{}}},
      entry);
}

// The construction tables the design root states: one per scope of each
// lowering an object is made of -- the lowering's own, and one per
// block it builds at each place of each of its generates, inside it -- each
// lowering's stated the first time an instantiation makes it and named
// by every later one.
//
//   const Instantiation entries[2] = {{(Erased)&Child::sv_create, &child},
//                                     ...};
//   const Instantiation g_places[2] = {{(Erased)&Top::sv_create_block_0, &g0},
//                                      {(Erased)&Top::sv_create_block_0, &g1}};
//   const Instantiation c_places[2] = {{nullptr, nullptr},
//                                      {(Erased)&Top::sv_create_block_1, &c1}};
//   const GeneratePlaces generates[2] = {{ConstantSpan(&g_places)},
//                                        {ConstantSpan(&c_places)}};
//   const int32_t constants[1] = {8};
//   const SourceLocation::Impl* supplied[1] = {&sv_data_0_3};
//   const ConstructionTable top = {ConstantSpan(&entries),
//                                  ConstantSpan(&generates),
//                                  ConstantSpan(&constants),
//                                  ConstantSpan(&supplied)};
class ConstructionTables {
 public:
  ConstructionTables(
      const mir::CompilationUnit& unit,
      const DesignInstantiations& instantiations,
      const SuppliedPieces& supplied,
      const std::map<std::string, mir::TypeId, std::less<>>& entry_types)
      : unit_(&unit),
        instantiations_(&instantiations),
        supplied_(&supplied),
        entry_types_(&entry_types) {
    for (const auto& [_, made] : instantiations.by_lowering) {
      Gather(made.body, std::nullopt, made.made);
    }
  }

  // The table of the lowering `made`, which is stated once.
  auto Of(const hir::LoweringRef& made) -> mir::ConstantId {
    if (const auto stated = of_lowering_.find(made.lowering);
        stated != of_lowering_.end()) {
      return stated->second;
    }
    const LoweringMade& found = Made(made);
    const mir::ConstantId table =
        Of(BodyRef{.unit = made.unit, .body = found.body}, std::nullopt,
           found.made, SuppliedTo(made));
    of_lowering_.emplace(made.lowering, table);
    return table;
  }

 private:
  // What one entry of a table makes: an object of the body `made`, or a block
  // of its block body `block`, built with the table `table`.
  struct Entry {
    BodyRef made;
    std::optional<mir::BlockBodyOrdinal> block;
    mir::ConstantId table;

    auto operator==(const Entry&) const -> bool = default;
  };

  // The places of one generate in a table: whether the blocks are handed the
  // index their loop stands at, and the entry at each place, absent where no
  // block stands.
  struct Places {
    bool handed_an_index = false;
    std::vector<std::optional<Entry>> places;
  };

  // What a table holds: an entry per object of each instantiation, then the
  // places of each generate, then the value of each elaboration constant, then
  // each piece of the text supplied to the definition from outside it, which
  // only the lowering's own scope has.
  struct Content {
    std::vector<Entry> instances;
    std::vector<Places> generates;
    std::vector<std::int32_t> elaboration_constants;
    std::span<const source::SpanId> supplied;
  };

  // Where blocks of one generate stand among the scopes the design builds of
  // one body: the body, the block body whose scope holds the generate, none
  // for the body's own, the generate, and one place of it, or every place
  // where `place` is none.
  struct GeneratePlace {
    std::string_view body;
    std::optional<hir::BlockBodyId> scope;
    std::size_t generate = 0;
    std::optional<std::size_t> place;

    // The place `k` of the same generate.
    [[nodiscard]] auto At(std::size_t k) const -> GeneratePlace {
      GeneratePlace at = *this;
      at.place = k;
      return at;
    }

    // The whole generate this place is one place of.
    [[nodiscard]] auto Whole() const -> GeneratePlace {
      GeneratePlace whole = *this;
      whole.place = std::nullopt;
      return whole;
    }

    auto operator<=>(const GeneratePlace&) const = default;
  };

  // A block built at the place `place` of a generate.
  struct BuiltBlock {
    std::size_t place = 0;
    const hir::PlacedBlock* block = nullptr;
  };

  // Records, for every generate of every scope the design builds, each block
  // built at each of its places.
  void Gather(
      std::string_view body, std::optional<hir::BlockBodyId> scope,
      const hir::ConstructionTable& layout) {
    const std::span<const hir::GeneratePlaces> generates = layout.Generates();
    for (std::size_t g = 0; g < generates.size(); ++g) {
      for (std::size_t k = 0; k < generates[g].places.size(); ++k) {
        const hir::PlacedBlock& block = generates[g].places[k];
        if (!block.body.has_value()) continue;
        built_at_[GeneratePlace{
                      .body = body,
                      .scope = scope,
                      .generate = g,
                      .place = std::nullopt}]
            .push_back(BuiltBlock{.place = k, .block = &block});
        Gather(body, block.body, block.made);
      }
    }
  }

  // The entry of the block `block` of the body `owner`.
  auto EntryOf(const BodyRef& owner, const hir::PlacedBlock& block) -> Entry {
    return Entry{
        .made = owner,
        .block = BlockBodyOrdinalOf(*block.body),
        .table = Of(owner, block.body, block.made, {})};
  }

  // The entry every block built at `at` anywhere holds, where they all hold
  // one, and nothing otherwise. That is a question of the place alone, so two
  // scopes answer it alike whichever of them is asked first.
  auto UniformEntryAt(const BodyRef& owner, const GeneratePlace& at)
      -> std::optional<Entry> {
    if (const auto known = uniform_entries_.find(at);
        known != uniform_entries_.end()) {
      return known->second;
    }
    // A body whose block holds an object of that same body -- a design element
    // instantiating itself under a generate (LRM 27.2) -- asks this of the
    // place again while working out the entries built there. No one entry is
    // held at such a place: an entry names the table its block is made with,
    // which holds the table of that object, which lists this place's entry
    // again, and no table can hold itself. So the question asked again is
    // answered with none, which is never wrong: the table asking then lists
    // the entry of each place it built a block at, and holds none at a place
    // it built none at, which it never reads.
    if (!answering_.insert(at).second) return std::nullopt;
    std::optional<Entry> held;
    if (const auto built = built_at_.find(at.Whole());
        built != built_at_.end()) {
      std::vector<Entry> entries;
      for (const BuiltBlock& found : built->second) {
        if (at.place.has_value() && found.place != *at.place) continue;
        entries.push_back(EntryOf(owner, *found.block));
      }
      if (!entries.empty() &&
          std::ranges::all_of(entries, [&](const Entry& entry) {
            return entry == entries.front();
          })) {
        held = entries.front();
      }
    }
    answering_.erase(at);
    uniform_entries_.emplace(at, held);
    return held;
  }

  // The table of a scope of the body `owner` laid out as `layout` -- the
  // body's own scope, or that of its block body `scope`: at each
  // instantiation it declares, how the lowering made there is made,
  // then at each place of each of its generates, how the block built there is
  // made, the value of each elaboration constant its code reads, and where each
  // of `supplied` lies. Scopes whose tables hold the same content are made with
  // one table -- the blocks of a loop handed different values that build
  // alike, above all -- so the tables follow what objects differ in rather
  // than how many there are. A table named by another is stated before it.
  auto Of(
      const BodyRef& owner, std::optional<hir::BlockBodyId> scope,
      const hir::ConstructionTable& layout,
      std::span<const source::SpanId> supplied) -> mir::ConstantId {
    Content content{
        .instances = {},
        .generates = {},
        .elaboration_constants =
            {layout.ElaborationConstants().begin(),
             layout.ElaborationConstants().end()},
        .supplied = supplied};
    for (const hir::LoweringRef& made : layout.Instantiated()) {
      content.instances.push_back(
          Entry{
              .made = BodyRef{.unit = made.unit, .body = Made(made).body},
              .block = std::nullopt,
              .table = Of(made)});
    }
    const std::span<const hir::GeneratePlaces> generates = layout.Generates();
    for (std::size_t g = 0; g < generates.size(); ++g) {
      const GeneratePlace generate{
          .body = owner.body,
          .scope = scope,
          .generate = g,
          .place = std::nullopt};
      Places& placed = content.generates.emplace_back(
          Places{
              .handed_an_index = generates[g].handed_an_index, .places = {}});
      // A place an object built no block at -- an alternative it did not
      // select (LRM 27.5) -- is never read there, so all it decides is which
      // tables are one, and it holds what that place holds wherever a block
      // was built at it.
      for (std::size_t k = 0; k < generates[g].places.size(); ++k) {
        const hir::PlacedBlock& block = generates[g].places[k];
        placed.places.push_back(
            block.body.has_value() ? std::optional{EntryOf(owner, block)}
                                   : UniformEntryAt(owner, generate.At(k)));
      }
      // Places that all hold one entry list it once, and the runtime reads it
      // at every place: every block the generate builds wherever it stands,
      // whichever places and how many this object built -- a loop's count is
      // its construction's (LRM 27.4) -- or failing that the places here.
      if (const std::optional<Entry> held = UniformEntryAt(owner, generate)) {
        placed.places = {held};
      } else if (std::ranges::all_of(placed.places, [&](const auto& at) {
                   return at == placed.places.front();
                 })) {
        placed.places.resize(std::min<std::size_t>(placed.places.size(), 1));
      }
    }
    return State(content);
  }

  // The table holding `content`, which tables holding the same entries share.
  auto State(const Content& content) -> mir::ConstantId {
    using abi::ConstructionTable;
    using abi::GeneratePlaces;
    using abi::Instantiation;
    mir::LibraryRecordBuilder<ConstructionTable> table(*unit_);
    table.Set(
        &ConstructionTable::instantiations,
        Table<Instantiation>(
            *unit_, content.instances.size(), [&](std::size_t i) {
              const Entry& made = content.instances[i];
              return EntryRecord(made, EntryTypeOf(made.made.unit));
            }));
    table.Set(
        &ConstructionTable::generates,
        Table<GeneratePlaces>(
            *unit_, content.generates.size(), [&](std::size_t g) {
              const Places& generate = content.generates[g];
              const mir::TypeId entry_type =
                  BlockEntryType(*unit_, generate.handed_an_index);
              mir::LibraryRecordBuilder<GeneratePlaces> places(*unit_);
              places.Set(
                  &GeneratePlaces::places,
                  Table<Instantiation>(
                      *unit_, generate.places.size(), [&](std::size_t k) {
                        const std::optional<Entry>& block = generate.places[k];
                        return block.has_value()
                                   ? EntryRecord(*block, entry_type)
                                   : NoEntryRecord();
                      }));
              return std::move(places).Build();
            }));
    std::vector<mir::ConstantValue> constants;
    constants.reserve(content.elaboration_constants.size());
    for (const std::int32_t value : content.elaboration_constants) {
      constants.push_back(mir::NumberConstant(value));
    }
    table.Set(
        &ConstructionTable::elaboration_constants,
        mir::ViewOf(
            *unit_,
            unit_->types
                .Get(table.TypeOf(&ConstructionTable::elaboration_constants))
                .Get<mir::MachineSpanType>()
                .element,
            std::move(constants)));
    std::vector<mir::ConstantValue> supplied;
    supplied.reserve(content.supplied.size());
    for (const source::SpanId piece : content.supplied) {
      supplied.push_back(
          mir::ConstantValue{mir::SourceLocationAddress(*unit_, piece)});
    }
    table.Set(
        &ConstructionTable::supplied_positions,
        mir::ViewOf(
            *unit_,
            unit_->types
                .Get(table.TypeOf(&ConstructionTable::supplied_positions))
                .Get<mir::MachineSpanType>()
                .element,
            std::move(supplied)));
    return std::move(table).Intern();
  }

  // The record of the entry `made`, its entry named at the type `entry_type`
  // that entry has.
  auto EntryRecord(const Entry& made, mir::TypeId entry_type)
      -> mir::ConstantValue {
    using abi::Instantiation;
    mir::LibraryRecordBuilder<Instantiation> record(*unit_);
    record.Set(
        &Instantiation::entry, ObjectEntry(made.made, made.block, entry_type));
    record.Set(&Instantiation::table, AddressOf(*unit_, made.table));
    return std::move(record).Build();
  }

  // A place this object built no block at -- an alternative it did not select
  // -- that no one entry fills, which holds no entry; the body's code never
  // reads one there.
  auto NoEntryRecord() -> mir::ConstantValue {
    using abi::Instantiation;
    mir::LibraryRecordBuilder<Instantiation> record(*unit_);
    record.Set(&Instantiation::entry, mir::NullConstant());
    record.Set(&Instantiation::table, mir::NullConstant());
    return std::move(record).Build();
  }

  // What the lowering `made` builds, as its lowering recorded it.
  [[nodiscard]] auto Made(const hir::LoweringRef& made) const
      -> const LoweringMade& {
    const auto found = instantiations_->by_lowering.find(made.lowering);
    if (found == instantiations_->by_lowering.end()) {
      throw InternalError(
          std::format(
              "hir_to_mir: an object of lowering '{}' is made, and what "
              "it builds was never recorded -- please report this as a bug",
              made.lowering));
    }
    return found->second;
  }

  // Each piece of the text supplied to the lowering `made`, as the root numbers
  // it.
  [[nodiscard]] auto SuppliedTo(const hir::LoweringRef& made) const
      -> std::span<const source::SpanId> {
    const auto found = supplied_->find(made.lowering);
    if (found == supplied_->end()) {
      throw InternalError(
          std::format(
              "hir_to_mir: the text supplied to lowering '{}' was never "
              "numbered by the design root -- please report this as a bug",
              made.lowering));
    }
    return found->second;
  }

  [[nodiscard]] auto EntryTypeOf(std::string_view unit) const -> mir::TypeId {
    const auto found = entry_types_->find(unit);
    if (found == entry_types_->end()) {
      throw InternalError(
          std::format(
              "hir_to_mir: an object of unit '{}' is made, and how its object "
              "entry is declared was never taken from what it published -- "
              "please report this as a bug",
              unit));
    }
    return found->second;
  }

  const mir::CompilationUnit* unit_;
  const DesignInstantiations* instantiations_;
  const SuppliedPieces* supplied_;
  const std::map<std::string, mir::TypeId, std::less<>>* entry_types_;
  // The table of each lowering stated so far, by the lowering's name.
  std::map<std::string_view, mir::ConstantId> of_lowering_;
  // Every block built at each generate of every scope the design builds.
  std::map<GeneratePlace, std::vector<BuiltBlock>> built_at_;
  // The one entry each place, or each generate, holds wherever a block was
  // built at it, once worked out.
  std::map<GeneratePlace, std::optional<Entry>> uniform_entries_;
  // The places whose one entry is being worked out.
  std::set<GeneratePlace> answering_;
};

// What the definition of one class states that its lineage decides, read
// before any class of the unit is changed, since stating the definition adds
// to the class it states.
struct LineageFacts {
  bool is_interface = false;
  bool is_class_object = false;
  // The body answering each callback the library makes on an object of the
  // class, and the field an object records the run-time class it was made of in
  // (LRM 6.22, 8.25), where it records one.
  LibraryBodies bodies;
  std::optional<mir::ClassFieldTarget> run_time_class;
  std::vector<mir::DispatchedBehavior> dispatch;
  std::vector<mir::InterfaceTable> interface_tables;
};

// The root a class's lineage ends at, where it ends at one: an interface
// extends none (LRM 8.26).
auto RootOf(const mir::CompilationUnit& unit, mir::ClassId id)
    -> std::optional<mir::ClassRef> {
  mir::ClassId at = id;
  while (const std::optional<mir::ClassId> base =
             mir::DeclaredBase(unit.GetClass(at))) {
    at = *base;
  }
  return unit.GetClass(at).base;
}

// The prototypes a body the library reaches through a class's definition is
// entered at. Every body answering a library callback is handed the object as
// the root every object is, then what every body answering that callback takes
// after its receiver -- the call's problem, for what `randomize()` asks of the
// variables, the constraints and the random objects (LRM 18.6), and where the
// handle to the object a shallow copy makes goes and where the copy was
// written (LRM 8.12) -- answering nothing. It follows from the callback alone,
// so a body of a class another unit defines, declared here without its
// signature, is entered at it too.
struct EntryPrototypes {
  mir::TypeId on_object;
  mir::TypeId on_object_and_problem;
  mir::TypeId on_object_problem_and_location;
  mir::TypeId on_object_copy_and_location;

  [[nodiscard]] auto Of(support::LibraryCallback callback) const
      -> mir::TypeId {
    switch (callback) {
      case support::LibraryCallback::kClassConstrain:
        return on_object_and_problem;
      case support::LibraryCallback::kClassRandVariables:
      case support::LibraryCallback::kClassRandObjects:
        return on_object_problem_and_location;
      case support::LibraryCallback::kClassClone:
        return on_object_copy_and_location;
      case support::LibraryCallback::kScopeBindChildPorts:
      case support::LibraryCallback::kScopeResolve:
      case support::LibraryCallback::kScopeInitialize:
      case support::LibraryCallback::kScopeCreateProcesses:
      case support::LibraryCallback::kClassPreRandomize:
      case support::LibraryCallback::kClassPostRandomize:
      case support::LibraryCallback::kClassKeepSampled:
        return on_object;
    }
    throw InternalError(
        "hir_to_mir: a callback no class definition answers is asked for its "
        "entry -- please report this as a bug");
  }
};

// Adds to `bodies` the body `answering` finds for each callback `answers`
// names, where it finds one, with the prototype of its entry.
template <typename Answers, typename Answering>
void AddBodies(
    LibraryBodies& bodies, const Answers& answers,
    const EntryPrototypes& prototypes, const Answering& answering) {
  for (const auto& [_, callback] : answers) {
    bodies.emplace(
        callback, answering(callback).transform([&](mir::CallableId body) {
          return LibraryBody{
              .body = body, .prototype = prototypes.Of(callback)};
        }));
  }
}

// What an object of `id`, a class another unit defines, dispatches on: its
// behaviors, answered by that unit.
auto DeclaredDispatchOf(const mir::CompilationUnit& unit, mir::ClassId id)
    -> std::vector<mir::DispatchedBehavior> {
  std::vector<mir::DispatchedBehavior> dispatch;
  for (const mir::VirtualSlot& behavior : mir::DispatchTableOf(unit, id)) {
    dispatch.push_back(
        mir::DispatchedBehavior{
            .behavior = behavior, .answered_by = std::nullopt});
  }
  return dispatch;
}

auto FactsOf(
    const mir::CompilationUnit& unit, mir::ClassId id,
    const EntryPrototypes& prototypes) -> LineageFacts {
  const mir::Class& cls = unit.GetClass(id);
  LineageFacts facts{
      .is_interface = cls.is_interface,
      .is_class_object = false,
      .bodies = {},
      .run_time_class = std::nullopt,
      .dispatch = {},
      .interface_tables = {}};
  if (cls.is_interface) {
    return facts;
  }
  facts.run_time_class = mir::RunTimeClassFieldOf(unit, id);
  const std::optional<mir::ClassRef> root = RootOf(unit, id);
  facts.is_class_object =
      root.has_value() &&
      std::holds_alternative<mir::ClassObjectRootRef>(*root);
  // The library calls most callbacks once on an object, so a class's
  // definition holds the nearest body its lineage gives. It keeps sampled
  // values by calling each class of the lineage, so a definition holds only
  // the class's own body for that.
  const auto nearest = [&](support::LibraryCallback callback) {
    return mir::CallbackBodyOf(unit, id, callback);
  };
  const auto own = [&](support::LibraryCallback callback) {
    return cls.CallbackBody(callback);
  };
  // A class whose instances are scopes of the hierarchy runs the phases on
  // them; what a unit published of its object has no instance of its own.
  if (cls.scope_declarations.has_value()) {
    AddBodies(facts.bodies, kScopeCallbacks, prototypes, nearest);
  }
  if (facts.is_class_object) {
    AddBodies(
        facts.bodies, kRandomizationReportingAtTheCall, prototypes, nearest);
    AddBodies(facts.bodies, kRandomizationConstrain, prototypes, nearest);
    AddBodies(facts.bodies, kRandomizationHooks, prototypes, nearest);
    AddBodies(facts.bodies, kClone, prototypes, nearest);
    AddBodies(facts.bodies, kKeepSampled, prototypes, own);
  }
  const std::map<mir::CallableId, std::optional<mir::CallableId>> given =
      mir::DispatchedBodies(unit, id);
  for (const mir::VirtualSlot& behavior : mir::DispatchTableOf(unit, id)) {
    facts.dispatch.push_back(
        mir::DispatchedBehavior{
            .behavior = behavior,
            .answered_by = given.at(behavior.introduced_by)});
  }
  for (const mir::ClassId iface : mir::InterfacesOf(unit, id)) {
    mir::InterfaceTable table{.of = iface, .answered_by = {}};
    for (const mir::VirtualSlot& requirement :
         mir::RequirementsOf(unit, iface)) {
      const auto answer = std::ranges::find_if(
          cls.conforming, [&](const mir::ConformingBehavior& conforming) {
            return conforming.interface_behavior == requirement;
          });
      if (answer == cls.conforming.end()) {
        throw InternalError(
            "hir_to_mir: a class states nothing about a method of an interface "
            "class it implements -- please report this as a bug");
      }
      table.answered_by.push_back(
          answer->answered_by.and_then([&](const mir::VirtualSlot& answering) {
            return given.at(answering.introduced_by);
          }));
    }
    facts.interface_tables.push_back(std::move(table));
  }
  return facts;
}

// Gives each body of `cls`, class `id`, that something reaches without knowing
// the object's class its entry: every one taking part in dispatch, answering
// a callback the library makes on an object, or answering, for a reader by
// name, the data objects it finds and the blocks a disable ends, that the class
// defines. One answering a callback is entered at that callback's prototype,
// and the rest at their own, handed the object as the root.
void AddEntries(
    mir::CompilationUnit& unit, mir::ClassId id, mir::Class& cls,
    const EntryPrototypes& prototypes) {
  const mir::TypeId root = mir::ObjectRootPointer(unit.types);
  std::vector<mir::CallableId> entered;
  for (const mir::CallableId callable : unit.CallablesOf(id).callables) {
    const mir::CallableDecl& decl = unit.callables.Get(callable);
    const bool reached_by_definition =
        mir::VirtualDispatchOf(decl).has_value() ||
        cls.CallbackAnsweredBy(callable).has_value();
    if (reached_by_definition && mir::IsDefinedHere(decl)) {
      entered.push_back(callable);
    }
  }
  for (const mir::CallableId method : entered) {
    const std::optional<support::LibraryCallback> callback =
        cls.CallbackAnsweredBy(method);
    const mir::TypeId prototype =
        callback.has_value()
            ? prototypes.Of(*callback)
            : EntryPrototypeOf(unit, unit.callables.Get(method).code, root);
    cls.entries.push_back(
        mir::MethodEntry{
            .method = method, .entry = EntryOf(unit, cls, method, prototype)});
  }
}

// What the library asks of an object of a class, as a constant of the unit,
// and its address.
auto ClassObjectInfoAddress(
    const mir::CompilationUnit& unit, const LibraryBodies& bodies)
    -> mir::ConstantValue {
  using abi::ClassObjectInfo;
  mir::LibraryRecordBuilder<ClassObjectInfo> info(unit);
  SetEntries(info, kRandomizationReportingAtTheCall, bodies);
  SetEntries(info, kRandomizationConstrain, bodies);
  SetEntries(info, kRandomizationHooks, bodies);
  SetEntries(info, kClone, bodies);
  SetEntries(info, kKeepSampled, bodies);
  return AddressOf(unit, std::move(info).Intern());
}

// The address of the definition of `of`, a class of this unit or another.
auto DefinitionAddress(const mir::CompilationUnit& unit, mir::ClassId of)
    -> mir::ConstantValue {
  return mir::ConstantValue{
      mir::StaticDataAddress(unit, mir::ClassDefinition{.cls = of})};
}

// The definition of class `id`, `cls`, from what its lineage decides.
//
//   {&Base::definition, &info, &class_object, &create, &end,
//    ConstantSpan(&rows), &methods, ConstantSpan(&summaries),
//    offsetof(Base, run_time_class), ConstantSpan({offsetof(Statics, count)}),
//    &link, &prepare, &initialize, &activate}
auto DefinitionOf(
    const mir::CompilationUnit& unit, mir::ClassId id, const mir::Class& cls,
    const LineageFacts& facts) -> mir::ConstantValue {
  using abi::InterfaceRow;
  using abi::ObjectDefinition;
  mir::LibraryRecordBuilder<ObjectDefinition> definition(unit);
  const std::optional<mir::ClassId> base = mir::DeclaredBase(cls);
  definition.Set(
      &ObjectDefinition::base,
      base.has_value() ? DefinitionAddress(unit, *base) : mir::NullConstant());
  definition.Set(
      &ObjectDefinition::scope, cls.scope_declarations.has_value()
                                    ? ScopeInfoAddress(unit, cls, facts.bodies)
                                    : mir::NullConstant());
  definition.Set(
      &ObjectDefinition::class_object,
      facts.is_class_object ? ClassObjectInfoAddress(unit, facts.bodies)
                            : mir::NullConstant());
  definition.Set(
      &ObjectDefinition::create,
      facts.is_class_object && !facts.is_interface
          ? mir::AddressConstant(
                mir::CreationRef{.of = id},
                definition.TypeOf(&ObjectDefinition::create))
          : mir::NullConstant());
  definition.Set(
      &ObjectDefinition::end,
      facts.is_interface ? mir::NullConstant()
                         : mir::AddressConstant(
                               mir::DestructorRef{.of = id},
                               definition.TypeOf(&ObjectDefinition::end)));
  definition.Set(
      &ObjectDefinition::interfaces,
      Table<InterfaceRow>(
          unit, facts.interface_tables.size(), [&](std::size_t i) {
            const mir::InterfaceTable& answered = facts.interface_tables[i];
            mir::LibraryRecordBuilder<InterfaceRow> row(unit);
            row.Set(&InterfaceRow::of, DefinitionAddress(unit, answered.of));
            row.Set(
                &InterfaceRow::table,
                mir::AddressConstant(
                    mir::InterfaceTableRef{.of = id, .iface = answered.of},
                    row.TypeOf(&InterfaceRow::table)));
            row.Set(
                &InterfaceRow::summaries,
                SummaryTable(unit, answered.answered_by));
            return std::move(row).Build();
          }));
  definition.Set(
      &ObjectDefinition::methods,
      facts.is_interface ? mir::NullConstant()
                         : mir::AddressConstant(
                               mir::DispatchTableRef{.of = id},
                               definition.TypeOf(&ObjectDefinition::methods)));
  definition.Set(
      &ObjectDefinition::summaries,
      facts.is_interface || facts.is_class_object
          ? SummaryTable(unit, {})
          : IntroducedSummaries(unit, cls, facts.dispatch));
  definition.Set(
      &ObjectDefinition::run_time_class_offset,
      facts.run_time_class.has_value() ? mir::ConstantValue{mir::OffsetOfValue{
                                             .member = *facts.run_time_class}}
                                       : mir::NumberConstant(0));
  std::vector<mir::ConstantValue> static_properties;
  if (cls.statics.has_value()) {
    for (const mir::FieldId field : unit.GetClass(*cls.statics).fields.Ids()) {
      static_properties.push_back(
          mir::ConstantValue{mir::OffsetOfValue{
              .member = mir::ClassFieldTarget{
                  .owner = *cls.statics, .slot = field}}});
    }
  }
  definition.Set(
      &ObjectDefinition::static_property_offsets,
      mir::ViewOf(
          unit,
          unit.types
              .Get(
                  definition.TypeOf(&ObjectDefinition::static_property_offsets))
              .Get<mir::MachineSpanType>()
              .element,
          std::move(static_properties)));
  const auto function_or_null = [&](std::optional<mir::CallableId> callable) {
    return callable.has_value() ? Function(unit, *callable)
                                : mir::NullConstant();
  };
  definition.Set(&ObjectDefinition::link, function_or_null(cls.link));
  definition.Set(&ObjectDefinition::prepare, function_or_null(cls.prepare));
  definition.Set(
      &ObjectDefinition::initialize, function_or_null(cls.initialize));
  definition.Set(&ObjectDefinition::activate, function_or_null(cls.activate));
  return std::move(definition).Build();
}

}  // namespace

void StateObjectDefinitions(mir::CompilationUnit& unit) {
  const std::optional<mir::TypeId> problem =
      ConstraintProblemParamTypeOf(unit, hir::SubroutineKind::kConstraintBlock);
  if (!problem.has_value()) {
    throw InternalError(
        "hir_to_mir: a constraint block takes no problem -- please report this "
        "as a bug");
  }
  // A body handed only the object is entered as the library enters a phase,
  // and one handed the call's problem too takes it as every body answering
  // such a callback declares it, with where the call was written after it
  // where the body reports there; and a copy is entered as the record holding
  // its entry states.
  const EntryPrototypes prototypes{
      .on_object = mir::LibraryRecordMemberType(unit, &abi::ScopeInfo::resolve),
      .on_object_and_problem = unit.types.Intern(
          mir::Type{mir::MachineFunctionType{
              .params = {mir::ObjectRootPointer(unit.types), *problem},
              .result = unit.builtins.void_type}}),
      .on_object_problem_and_location = unit.types.Intern(
          mir::Type{mir::MachineFunctionType{
              .params =
                  {mir::ObjectRootPointer(unit.types), *problem,
                   unit.builtins.source_location},
              .result = unit.builtins.void_type}}),
      .on_object_copy_and_location =
          mir::LibraryRecordMemberType(unit, &abi::ClassObjectInfo::clone)};
  std::vector<std::optional<LineageFacts>> facts;
  std::vector<std::vector<mir::DispatchedBehavior>> declared;
  facts.reserve(unit.classes.size());
  declared.reserve(unit.classes.size());
  for (const mir::ClassId id : unit.classes.Ids()) {
    const bool elsewhere = mir::IsDefinedElsewhere(unit, id);
    facts.push_back(
        elsewhere ? std::nullopt
                  : std::optional<LineageFacts>{FactsOf(unit, id, prototypes)});
    declared.push_back(
        elsewhere && !unit.GetClass(id).is_interface
            ? DeclaredDispatchOf(unit, id)
            : std::vector<mir::DispatchedBehavior>{});
  }
  std::vector<std::pair<mir::ClassId, mir::ConstantValue>> definitions;
  unit.classes =
      std::move(unit.classes)
          .TransformValues([&](mir::ClassId id, mir::Class cls) {
            const std::optional<LineageFacts>& stated = facts[id.value];
            if (!stated.has_value()) {
              cls.dispatch = std::move(declared[id.value]);
              return cls;
            }
            AddEntries(unit, id, cls, prototypes);
            cls.dispatch = stated->dispatch;
            cls.interface_tables = stated->interface_tables;
            definitions.emplace_back(id, DefinitionOf(unit, id, cls, *stated));
            return cls;
          });
  for (auto& [id, definition] : definitions) {
    unit.DefineStaticData(
        mir::ClassDefinition{.cls = id}, std::move(definition));
  }
}

auto BlockEntryType(const mir::CompilationUnit& unit, bool handed_its_index)
    -> mir::TypeId {
  std::vector<mir::TypeId> params{
      unit.builtins.scope_ptr, unit.builtins.hierarchy_segment,
      mir::ConstructionTablePointer(unit.types)};
  if (handed_its_index) params.push_back(unit.builtins.integer);
  return unit.types.Intern(
      mir::Type{mir::MachineFunctionType{
          .params = std::move(params), .result = mir::ScopeBox(unit.types)}});
}

auto StateConstructionTables(
    const mir::CompilationUnit& unit, const hir::LoweringRef& root,
    const DesignInstantiations& instantiations, const SuppliedPieces& supplied,
    const std::map<std::string, mir::TypeId, std::less<>>& entry_types)
    -> mir::ConstantId {
  return ConstructionTables(unit, instantiations, supplied, entry_types)
      .Of(root);
}

}  // namespace lyra::lowering::hir_to_mir
