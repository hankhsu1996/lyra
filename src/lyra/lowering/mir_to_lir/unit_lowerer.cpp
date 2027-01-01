#include "lyra/lowering/mir_to_lir/unit_lowerer.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/lir/class_id.hpp"
#include "lyra/lir/closure_id.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/function_registry.hpp"
#include "lyra/lir/integral_constant.hpp"
#include "lyra/lir/member_ref.hpp"
#include "lyra/lir/record_id.hpp"
#include "lyra/lir/referent.hpp"
#include "lyra/lir/symbol_name.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lowering/mir_to_lir/function_lowerer.hpp"
#include "lyra/mir/block_body_ordinal.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/dispatch_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/library_records.hpp"
#include "lyra/mir/linkage.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type_declaration_ref.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::mir_to_lir {

namespace {

// What `object` adds to the symbol of the entry making it, or nothing for the
// object every instance of the unit is.
auto ObjectSymbolPartOf(const mir::ObjectOfBody& object)
    -> std::optional<lir::SymbolPart> {
  return std::visit(
      Overloaded{
          [](const mir::RootObject&) -> std::optional<lir::SymbolPart> {
            return std::nullopt;
          },
          [](mir::BlockBodyOrdinal block) -> std::optional<lir::SymbolPart> {
            return lir::SymbolPart::Ordinal(block.value);
          },
          [](const mir::StaticsObject& statics)
              -> std::optional<lir::SymbolPart> {
            return lir::SymbolPartOf(statics.class_path);
          }},
      object);
}

// What a record is laid out as below MIR. An untagged union is a structure of
// its one storage, which every member is read and written through as MIR
// states (LRM 7.3), so nothing below MIR tells it from one; a tagged union
// keeps its members overlaid and its tag (LRM 7.3.2).
auto TranslateRecordKind(mir::RecordKind kind) -> lir::RecordKind {
  switch (kind) {
    case mir::RecordKind::kStruct:
    case mir::RecordKind::kUnion:
      return lir::RecordKind::kStruct;
    case mir::RecordKind::kTaggedUnion:
      return lir::RecordKind::kTaggedUnion;
  }
  throw InternalError("mir_to_lir: unknown record kind");
}

// A call of an operation the language does not give its type is a call no
// program states, so it is the compiler's own defect.
[[noreturn]] void RefuseOperationNotGiven(support::ValueOperation answers) {
  throw InternalError(
      std::format(
          "mir_to_lir: a call names the operation \"{}\" of a type the "
          "language gives no such operation -- please report this as a bug",
          support::ValueOperationName(answers)));
}

}  // namespace

auto UnitLowerer::LowerUnit(
    const mir::CompilationUnit& mir, diag::DiagnosticSink& sink)
    -> std::optional<UnitLowerer> {
  mir::RequireLegalized(mir, "mir_to_lir");
  UnitLowerer lowerer(mir, sink);
  lowerer.Populate();
  // What a class answers about its parts reads the class whole.
  if (lowerer.Reported()) return std::nullopt;
  lowerer.StateClassSteps();
  return lowerer;
}

auto UnitLowerer::LowerStaticDataDefinitions(const mir::CompilationUnit& mir)
    -> lir::CompilationUnit {
  // A datum's value is the build's own, stating nothing a design could have
  // this target refuse, so a refusal here is the compiler's.
  diag::DiagnosticSink sink;
  UnitLowerer lowerer(mir, sink);
  // An artifact is named by what it holds, and two that one link composes
  // cannot share a name; no body's name holds a space (LRM 5.6.1).
  lowerer.out_.body_name = std::format("{} data", mir.body_name);
  lowerer.DeclareLibraryRecords();
  for (const auto& [id, value] : mir.static_data_definitions) {
    lowerer.out_.definitions.push_back(
        lowerer.StaticDatumDefinition(id, value));
  }
  if (sink.HasErrors()) {
    throw InternalError(
        "mir_to_lir: the value of a body's static datum was refused -- please "
        "report this as a bug");
  }
  return std::move(lowerer.out_);
}

void UnitLowerer::DeclareLibraryRecords() {
  for (const mir::LibraryRecordDecl& record : mir_->library_records) {
    out_.library_records.emplace(record.decl, TranslateTypes(record.members));
  }
}

void UnitLowerer::Populate() {
  // Every identity a declaration gives the unit is taken before any body is
  // lowered, because a body may name a function whose own body is lowered
  // later -- including itself, and a body may build a closure whose own body
  // is lowered after it. Only a callable this unit defines becomes a
  // function of the unit, whoever declares it, so a bodyless one takes no
  // function identity and is reached by the symbol whoever defines it emits.
  std::vector<std::optional<lir::FunctionId>> functions(
      mir_->callables.size(), std::nullopt);
  for (const mir::CallableId id : mir_->callables.Ids()) {
    const mir::CallableDecl& callable = mir_->callables.Get(id);
    if (mir::IsDefinedHere(callable)) {
      functions.at(id.value) = out_.functions.Declare(
          lir::FunctionDecl{
              .name = CallableSymbolOf(id),
              .linkage =
                  mir::LinkageOf(*mir_, mir::CallableTarget{.callable = id}),
              .can_unwind = callable.code.can_unwind,
              .never_inline = callable.code.never_inline});
    }
  }
  functions_ = {mir_->callables.size(), std::move(functions)};

  std::vector<std::optional<lir::DispatchOrdinal>> ordinals(
      mir_->callables.size(), std::nullopt);
  for (const mir::ClassId id : mir_->classes.Ids()) {
    TakeDispatchOrdinals(id, ordinals);
    if (!mir_->GetClass(id).defining_unit.has_value()) {
      class_identities_.emplace(id, out_.classes.Declare());
    }
  }
  ordinals_ = {mir_->callables.size(), std::move(ordinals)};

  // So is every record of the language's own values this unit defines. A
  // structure C code reads is machine data, which no declaration of LIR stands
  // behind.
  for (const mir::RecordId id : mir_->records.Ids()) {
    const mir::RecordDecl& decl = mir_->GetRecord(id);
    if (!decl.defining_unit.has_value() &&
        std::holds_alternative<mir::LanguageLayout>(decl.layout)) {
      record_identities_.emplace(id, out_.records.Declare());
    }
  }

  std::vector<lir::ClosureId> closures;
  closures.reserve(mir_->closures.size());
  for (std::size_t i = 0; i < mir_->closures.size(); ++i) {
    closures.push_back(out_.closures.Declare());
  }
  closure_identities_ = {mir_->closures.size(), std::move(closures)};

  DeclareLibraryRecords();

  // What every record this unit defines is made of is settled before any body
  // lowers, since a body reaching a member of one reads it -- a method of the
  // record included.
  for (const mir::RecordId id : mir_->records.Ids()) {
    const mir::RecordDecl& decl = mir_->GetRecord(id);
    if (decl.defining_unit.has_value() ||
        !std::holds_alternative<mir::LanguageLayout>(decl.layout)) {
      continue;
    }
    out_.records.Define(RecordDeclaration(id), LowerRecord(id));
  }
  // What every closure captures is settled before any body lowers as well,
  // since a body holding a closure's value asks whether ending it ends any of
  // its captures. Its invoke is a function like any other body's, reading them
  // through the receiver it takes, and lowers with the bodies below.
  for (const mir::ClosureId id : mir_->closures.Ids()) {
    const mir::ClosureDecl& decl = mir_->GetClosure(id);
    lir::Closure closure;
    closure.captures.reserve(decl.fields.size());
    for (const mir::FieldId field : decl.fields.Ids()) {
      closure.captures.push_back(
          lir::Member{.type = TranslateType(decl.fields.Get(field).type)});
    }
    closure.invoke = FunctionOf(mir_->BodyOf(id));
    out_.closures.Define(ClosureDeclaration(id), std::move(closure));
  }
  // A variable the unit's namespace owns -- a package's (LRM 26.2), a
  // `$unit` scope's (LRM 3.12.1) -- is one cell for the whole program that no
  // instance holds, so the unit publishes it under a symbol instead. Every
  // reader reaches it by that name, this unit's own bodies included, since a
  // namespace has no instance for a receiver to arrive through.
  // A variable of another unit's namespace is that unit's to hold.
  for (const mir::StaticVariableId id : mir_->static_variables.Ids()) {
    if (mir_->static_variables.Get(id).defining_unit.has_value()) continue;
    out_.static_storage.push_back(
        lir::StaticStorage{
            .symbol = StaticVariableSymbolOf(id),
            .type = TranslateType(mir_->static_variables.Get(id).type)});
  }

  // A cell a class owns rather than an object of it (LRM 8.9) is that same one
  // cell for the whole program, under a name qualified one step further. Below
  // here there is no class for it to hang on -- only storage a symbol reaches
  // -- so it joins the list a namespace variable is on, and the class it was
  // declared by survives only in the name.
  for (const mir::ClassId id : mir_->classes.Ids()) {
    const mir::Class& cls = mir_->GetClass(id);
    // A class another unit defines holds its cells there.
    if (cls.defining_unit.has_value()) continue;
    for (const mir::StaticPropertyId prop_id : cls.static_properties.Ids()) {
      out_.static_storage.push_back(
          lir::StaticStorage{
              .symbol = StaticPropertySymbolOf(
                  mir::StaticPropertyRef{.owner = id, .prop = prop_id}),
              .type = TranslateType(cls.static_properties.Get(prop_id).type)});
    }
  }

  // What every class of this unit declares is settled before any body lowers
  // too, since a type a body names may be spelled by the class it is an object
  // of.
  for (const mir::ClassId id : mir_->classes.Ids()) {
    const mir::Class& declared = mir_->GetClass(id);
    if (declared.defining_unit.has_value()) continue;
    out_.classes.Define(LirClass(id), LowerClass(id, declared));
  }
  if (const mir::RootedTree* tree = mir::RootedTreeOf(*mir_)) {
    out_.root = LirClass(tree->root);
  }

  for (const auto& [id, value] : mir_->static_data_definitions) {
    out_.definitions.push_back(StaticDatumDefinition(id, value));
  }

  // The symbol each name a scope exports under is called by (LRM 35.5.3).
  for (const mir::ForeignScopeEntry& shared : mir_->foreign_scope_entries) {
    LowerFunction(
        out_.functions.Declare(
            lir::FunctionDecl{
                .name = shared.linkage.foreign_name,
                .linkage = mir::ForeignScopeEntryLinkage(),
                .can_unwind = shared.definition.can_unwind,
                .never_inline = shared.definition.never_inline}),
        FunctionLowerer(*this, shared.definition));
  }

  for (const mir::CallableId id : mir_->callables.Ids()) {
    const std::optional<lir::FunctionId>& function = functions_.Get(id);
    if (!function.has_value()) {
      continue;
    }
    const auto* closure =
        std::get_if<mir::DeclaredByClosure>(&mir_->OwnerOf(id));
    LowerFunction(
        *function, closure != nullptr
                       ? FunctionLowerer(*this, closure->closure)
                       : FunctionLowerer(*this, mir_->callables.Get(id).code));
  }
}

void UnitLowerer::LowerFunction(lir::FunctionId id, FunctionLowerer body) {
  auto fn = std::move(body).Run(out_.functions.Declaration(id).name);
  if (!fn) {
    Report(std::move(fn.error()));
    return;
  }
  out_.functions.Define(id, *std::move(fn));
}

auto UnitLowerer::ResolveTarget(
    lir::TypeId type, support::ValueOperation answers) const
    -> mir::TypeOperationTarget {
  const auto stated = mir_type_of_.find(type);
  if (stated == mir_type_of_.end()) {
    throw InternalError(
        std::format(
            "mir_to_lir: the operation \"{}\" is asked at a type no type of "
            "the unit's model translates to -- please report this as a bug",
            support::ValueOperationName(answers)));
  }
  return mir::TypeOperationTarget{.type = stated->second, .answers = answers};
}

auto UnitLowerer::DeclareTypeOperationFunction(
    const lir::TypeOperation& operation, const mir::TypeOperationTarget& target)
    -> lir::FunctionId {
  const std::optional<mir::CallableCode> declared =
      mir::OperationDeclarationOf(*mir_, target);
  std::vector<lir::SymbolPart> arguments;
  arguments.reserve(operation.arguments.size());
  for (const lir::TypeId argument : operation.arguments) {
    arguments.push_back(lir::SymbolPartOf(out_, argument));
  }
  const lir::FunctionId function = out_.functions.Declare(
      lir::FunctionDecl{
          .name = lir::TypeOperationSymbol(
              out_.body_name, lir::SymbolPartOf(out_, operation.type),
              operation.answers, arguments),
          .linkage = mir::LinkageOf(*mir_, target),
          .can_unwind = !declared.has_value() || declared->can_unwind,
          .never_inline = declared.has_value() && declared->never_inline});
  out_.type_operations.insert_or_assign(operation, function);
  return function;
}

void UnitLowerer::AddPending(
    const lir::TypeOperation& operation,
    const mir::TypeOperationTarget& target) {
  if (!visited_.insert(operation).second) {
    return;
  }
  pending_.push_back(
      PendingOperation{.operation = operation, .target = target});
}

void UnitLowerer::MarkOperationUsed(const lir::TypeOperation& operation) {
  if (!operation.arguments.empty()) {
    throw InternalError(
        std::format(
            "mir_to_lir: the operation \"{}\" is found used below MIR at a "
            "type argument, which only a call MIR states can name -- please "
            "report this as a bug",
            support::ValueOperationName(operation.answers)));
  }
  AddPending(operation, ResolveTarget(operation.type, operation.answers));
}

auto UnitLowerer::LowerPendingOperations(const OperationBodyProvider& bodies)
    -> bool {
  std::vector<PendingOperation> pending = std::exchange(pending_, {});
  for (const auto& [operation, target] : pending) {
    std::optional<mir::CallableCode> body = bodies(target);
    const auto called = out_.type_operations.find(operation);
    if (!body.has_value()) {
      if (called != out_.type_operations.end()) {
        RefuseOperationNotGiven(operation.answers);
      }
      out_.type_operations.emplace(operation, std::nullopt);
      continue;
    }
    const lir::FunctionId function =
        called != out_.type_operations.end()
            ? *called->second
            : DeclareTypeOperationFunction(operation, target);
    LowerFunction(function, FunctionLowerer(*this, *body));
  }
  return !pending.empty();
}

auto UnitLowerer::Finish() && -> lir::CompilationUnit {
  // Every body is lowered by now, so every constant one names is in the pool.
  // A definition several bodies each state reads its own artifact's copy of
  // each, which holds what every other copy holds.
  std::vector<lir::ConstantDecl> constants;
  constants.reserve(mir_->constants.size());
  for (const mir::ConstantId id : mir_->constants.Ids()) {
    const mir::ConstantDecl& constant = mir_->constants.Get(id);
    constants.push_back(
        lir::ConstantDecl{
            .type = TranslateType(constant.type),
            .value = LowerConstant(constant.type, constant.value)});
  }
  out_.constants = base::Translation<lir::ConstantId, lir::ConstantDecl>(
      mir_->constants.size(), std::move(constants));
  return std::move(out_);
}

auto BringUpEntrySymbol(std::string_view unit_name, mir::BringUpEntry entry)
    -> std::string {
  switch (entry) {
    case mir::BringUpEntry::kInstallStorage:
      return lir::NamespaceStorageInstallSymbol(unit_name);
    case mir::BringUpEntry::kInitializeStorage:
      return lir::NamespaceStorageInitializeSymbol(unit_name);
    case mir::BringUpEntry::kActivate:
      return lir::NamespaceActivateSymbol(unit_name);
  }
  throw InternalError("mir_to_lir: unknown bring-up entry");
}

auto UnitLowerer::NamespaceCallableSymbolOf(mir::CallableId id) const
    -> std::string {
  return std::visit(
      Overloaded{
          // A foreign name is program-global and crosses as itself (LRM 35.4).
          [](const mir::ReachedByLinkageName& r) {
            return std::string{r.name};
          },
          [&](const mir::ReachedByName& r) {
            return lir::NamespaceCallableSymbol(
                mir_->name, lir::SymbolPart::Name(r.name));
          },
          // A namespace is brought up by the unit's name, which is how the
          // design root calls it.
          [&](const mir::ReachedByBringUpEntry& r) {
            return BringUpEntrySymbol(mir_->name, r.entry);
          },
          // Making an object of one body is making an object of that body's
          // classes, so the entry is the body's.
          [&](const mir::ReachedAsObjectEntry& r) {
            return lir::ObjectEntrySymbol(
                mir_->name, mir_->body_name, ObjectSymbolPartOf(*r.object));
          },
          // Another unit spells a body of its namespace the same way.
          [](const mir::ReachedInAnotherUnit& r) {
            return lir::NamespaceCallableSymbol(
                r.unit_name, lir::SymbolPart::Name(r.name));
          },
          [&](const mir::ReachedByPosition& r) {
            return lir::NamespaceCallableSymbol(
                out_.body_name, lir::SymbolPart::Ordinal(r.position.value));
          }},
      mir::NamespaceReachOf(*mir_, id));
}

auto UnitLowerer::BaseType(const mir::ClassRef& base) -> lir::TypeId {
  const auto library_class = [&](support::LibraryDecl decl) {
    return out_.types.Intern(
        lir::Type{lir::LibraryType{.decl = decl, .args = {}}});
  };
  return std::visit(
      Overloaded{
          [&](const mir::ClassId& declared) {
            return ClassValueType(declared);
          },
          [&](const mir::ObjectTreeRootRef&) {
            return library_class(support::LibraryDecl::kScope);
          },
          [&](const mir::ClassObjectRootRef&) {
            return library_class(support::LibraryDecl::kClassObject);
          },
          [&](const mir::ObjectRootRef&) {
            return library_class(support::LibraryDecl::kObjectRoot);
          }},
      base);
}

auto UnitLowerer::ExtendedType(const mir::ClassRef& base) -> lir::TypeId {
  if (const auto* declared = std::get_if<mir::ClassId>(&base)) {
    StateEveryMember(*declared);
  }
  return BaseType(base);
}

namespace {

// What the name every body of a dispatching method's behavior is reached by
// contributes to a symbol.
auto DispatchNamePart(const mir::DispatchName& name) -> lir::SymbolPart {
  return std::visit(
      Overloaded{
          [](std::string_view source) { return lir::SymbolPart::Name(source); },
          [](support::LibraryCallback function) {
            return lir::SymbolPart::LibraryCallback(function);
          }},
      name);
}

}  // namespace

auto UnitLowerer::ClassBodySymbolOf(mir::CallableId id) const -> std::string {
  const mir::ClassBodyReach reach = mir::ClassBodyReachOf(*mir_, id);
  const mir::ClassId declaring = mir::DeclaringClassOf(*mir_, id);
  const mir::Class& cls = mir_->GetClass(declaring);
  const auto callable = [&](lir::SymbolPart part) {
    return lir::ClassCallableSymbol(
        ClassQualifier(cls), ClassPart(declaring), std::move(part));
  };
  return std::visit(
      Overloaded{
          [&](const mir::ReachedAsMethodEntry& entry) {
            return lir::MethodEntrySymbol(
                ClassQualifier(cls), ClassPart(declaring),
                DispatchNamePart(mir::DispatchNameOf(*mir_, entry.method)));
          },
          [&](const mir::ReachedByCallback& answered) {
            return callable(
                lir::SymbolPart::LibraryCallback(answered.callback));
          },
          [&](mir::ReachedAsDeclarerRecorder) {
            return callable(lir::SymbolPart::DeclarerRecorder());
          },
          [&](mir::ReachedAsCopyAssignment) {
            return callable(lir::SymbolPart::CopyAssignment());
          },
          [&](const mir::ReachedByName& named) {
            return callable(lir::SymbolPart::Name(named.name));
          },
          [&](const mir::ReachedByPosition& placed) {
            return callable(lir::SymbolPart::Ordinal(placed.position.value));
          }},
      reach);
}

auto UnitLowerer::EntryBody(mir::CallableId method, lir::TypeId prototype)
    -> lir::TableBody {
  const mir::ClassId declaring = mir::DeclaringClassOf(*mir_, method);
  const mir::Class& owner = mir_->GetClass(declaring);
  // The entry a class of this unit gives a method is a callable of the class,
  // entered as any other is.
  if (const std::optional<mir::CallableId> entry = owner.EntryOf(method)) {
    return ReferentOfCallable(*entry, prototype);
  }
  // A class another unit defines states no entry, and every unit names the
  // entry of each of its methods by the method it enters.
  if (!owner.defining_unit.has_value()) {
    throw InternalError(
        "mir_to_lir: a method of a class of this unit is reached through an "
        "entry the class does not have -- please report this as a bug");
  }
  const std::string_view qualifier = ClassQualifier(owner);
  lir::SymbolPart class_part = ClassPart(declaring);
  return lir::ExternalFunctionReferent{
      .symbol = lir::MethodEntrySymbol(
          qualifier, std::move(class_part),
          DispatchNamePart(mir::DispatchNameOf(*mir_, method))),
      .prototype = prototype};
}

void UnitLowerer::TakeDispatchOrdinals(
    mir::ClassId cls,
    std::vector<std::optional<lir::DispatchOrdinal>>& ordinals) const {
  // Which behavior a callable introduces is independent of whether this
  // unit defines it: a callable may have a body and introduce nothing,
  // introduce something and have no body (LRM 8.21), both, or neither.
  const std::span<const mir::CallableId> introduced =
      mir::IntroducedBehaviors(*mir_, cls);
  for (std::uint32_t at = 0; at < introduced.size(); ++at) {
    ordinals.at(introduced[at].value) = lir::DispatchOrdinal{.value = at};
  }
}

auto UnitLowerer::LowerClass(mir::ClassId owner, const mir::Class& cls)
    -> lir::Class {
  lir::Class out;
  out.identity = cls.identity;
  out.linkage = mir::LinkageOf(*mir_, owner);
  out.base = cls.base.transform(
      [&](const mir::ClassRef& base) { return ExtendedType(base); });

  for (const mir::FieldId id : cls.fields.Ids()) {
    const mir::FieldDecl& field = cls.fields.Get(id);
    out.members.push_back(
        lir::Member{
            .type = TranslateType(field.type),
            .initializer =
                field.initializer.transform([&](mir::CallableId initializer) {
                  return FunctionOf(initializer);
                })});
  }
  out.dispatch = LowerDispatch(cls);
  out.interface_tables = LowerInterfaceTables(cls);
  return out;
}

auto UnitLowerer::StaticDataSymbolOf(mir::StaticDataId data) const
    -> std::string {
  return std::visit(
      Overloaded{
          [&](const mir::SourceLocation& at) {
            return lir::StaticDataSymbol(mir_->body_name, at.piece);
          },
          [&](const mir::CallableAccesses& of) {
            return lir::AccessesOfSymbol(CallableSymbolOf(of.callable));
          },
          [&](const mir::MethodAccesses& of) {
            return lir::AccessesOfSymbol(
                MethodSymbolOf({.of = of.cls, .name = of.name}));
          },
          [&](const mir::ClassDefinition& of) {
            return DefinitionSymbolOf(of.cls);
          },
          [](const mir::ProgramRunTimeClass& of) {
            return lir::ProgramRunTimeClassSymbol(
                of.specialization, of.class_path);
          },
          [](const mir::RunTimeClassPattern& of) {
            return lir::RunTimeClassPatternSymbol(
                of.specialization, of.class_path);
          },
          [](const mir::TypedefTypespec& of) {
            return lir::TypedefTypespecSymbol(
                of.declaration.unit_name, of.declaration.path);
          },
          [](const mir::NamespaceDeclarations& of) {
            return lir::NamespaceDeclarationsSymbol(of.unit_name);
          }},
      mir_->static_data.Get(data));
}

auto UnitLowerer::StaticDatumDefinition(
    mir::StaticDataId data, const mir::ConstantValue& value)
    -> lir::GlobalConstant {
  const mir::StaticDataKey& key = mir_->static_data.Get(data);
  const mir::TypeId type = mir::StaticDataTypeOf(*mir_, key);
  return lir::GlobalConstant{
      .symbol = StaticDataSymbolOf(data),
      .linkage = mir::LinkageOf(*mir_, key),
      .type = TranslateType(type),
      .initializer = LowerConstant(type, value)};
}

auto UnitLowerer::DefinitionSymbolOf(mir::ClassId of) const -> std::string {
  const mir::Class& cls = mir_->GetClass(of);
  const std::string_view qualifier = ClassQualifier(cls);
  lir::SymbolPart class_part = ClassPart(of);
  return lir::ClassDefinitionSymbol(qualifier, std::move(class_part));
}

auto UnitLowerer::StaticVariableSymbolOf(mir::StaticVariableId variable) const
    -> std::string {
  return lir::NamespaceVariableSymbol(
      mir::DefiningUnitOf(
          *mir_, mir_->static_variables.Get(variable).defining_unit),
      lir::SymbolPartOf(
          mir::NameOf(mir_->named_static_variables, variable), variable.value));
}

auto UnitLowerer::StaticPropertySymbolOf(
    const mir::StaticPropertyRef& ref) const -> std::string {
  const mir::Class& cls = mir_->GetClass(ref.owner);
  const std::string_view qualifier = ClassQualifier(cls);
  lir::SymbolPart class_part = ClassPart(ref.owner);
  return lir::StaticPropertySymbol(
      qualifier, std::move(class_part),
      lir::SymbolPartOf(
          mir::NameOf(cls.named_static_properties, ref.prop), ref.prop.value));
}

auto UnitLowerer::ClassPart(mir::ClassId id) const -> lir::SymbolPart {
  return lir::SymbolPartOf(mir_->GetClass(id).identity);
}

auto UnitLowerer::ClassQualifier(const mir::Class& cls) const
    -> std::string_view {
  if (cls.defining_unit.has_value()) {
    return *cls.defining_unit;
  }
  return lir::QualifierOf(out_, cls.identity);
}

auto UnitLowerer::LowerConstant(
    mir::TypeId type, const mir::ConstantValue& value) -> lir::Constant {
  return std::visit(
      Overloaded{
          [](const mir::IntegralValue& v) -> lir::Constant {
            return {lir::ConstantIntegral{
                .value = lir::IntegralConstant{
                    .value_words = v.planes.value_words,
                    .state_words = v.planes.state_words}}};
          },
          [](const mir::MachineIntValue& v) -> lir::Constant {
            return {lir::ConstantInt{.value = v.value}};
          },
          [](const mir::FloatingValue& v) -> lir::Constant {
            return {lir::ConstantFloating{.value = v.value}};
          },
          [&](const mir::OffsetOfValue& v) -> lir::Constant {
            return {lir::ConstantOffsetOf{.member = MemberRef(v.member)}};
          },
          [](const mir::NullValue&) -> lir::Constant {
            return {lir::ConstantNull{}};
          },
          [](const mir::CStringValue& v) -> lir::Constant {
            return {
                lir::ConstantPointer{.to = lir::TextReferent{.text = v.text}}};
          },
          [&](const mir::PointerValue& v) -> lir::Constant {
            return {lir::ConstantPointer{.to = ReferentOf(v.to, v.type)}};
          },
          // A structure's parts are of the types its type declares its
          // members at.
          [&](const mir::RecordValue& v) -> lir::Constant {
            const std::span<const mir::TypeId> members =
                *mir::StructurePartTypes(*mir_, type);
            lir::ConstantRecord record;
            record.parts.reserve(v.parts.size());
            for (std::size_t i = 0; i < v.parts.size(); ++i) {
              record.parts.push_back(LowerConstant(members[i], v.parts[i]));
            }
            return {std::move(record)};
          },
          [&](const mir::ArrayValue& v) -> lir::Constant {
            const mir::TypeId element =
                mir::ArrayShapeOf(mir_->types, type)->element;
            lir::ConstantArray array;
            array.elements.reserve(v.elements.size());
            for (const mir::ConstantValue& part : v.elements) {
              array.elements.push_back(LowerConstant(element, part));
            }
            return {std::move(array)};
          },
          [](const mir::SpanValue& v) -> lir::Constant {
            return {lir::ConstantSpan{.array = TranslateConstant(v.array)}};
          }},
      value.value);
}

auto UnitLowerer::ReferentOf(
    const mir::ReferenceTarget& target, mir::TypeId named) -> lir::Referent {
  return std::visit(
      Overloaded{
          [](const mir::LocalRef&) -> lir::Referent {
            throw InternalError(
                "mir_to_lir: the address of a local is held where only an "
                "address fixed before the program runs may be -- please "
                "report this as a bug");
          },
          [](const mir::ConstantRef& r) -> lir::Referent {
            return lir::ConstantReferent{
                .constant = TranslateConstant(r.constant)};
          },
          // A class's definition is named by the class, as what ends its
          // objects and the tables they dispatch through are.
          [&](const mir::StaticDataRef& r) -> lir::Referent {
            const auto by_symbol = [&] -> lir::Referent {
              return lir::SharedStorageReferent{
                  .symbol = StaticDataSymbolOf(r.data)};
            };
            return std::visit(
                Overloaded{
                    [&](const mir::SourceLocation&) { return by_symbol(); },
                    [&](const mir::CallableAccesses&) { return by_symbol(); },
                    [&](const mir::MethodAccesses&) { return by_symbol(); },
                    [&](const mir::ClassDefinition& of) -> lir::Referent {
                      return lir::DefinitionReferent{.cls = LirClass(of.cls)};
                    },
                    [&](const mir::ProgramRunTimeClass&) {
                      return by_symbol();
                    },
                    [&](const mir::RunTimeClassPattern&) {
                      return by_symbol();
                    },
                    [&](const mir::TypedefTypespec&) { return by_symbol(); },
                    [&](const mir::NamespaceDeclarations&) {
                      return by_symbol();
                    }},
                mir_->static_data.Get(r.data));
          },
          [&](const mir::StaticVariableRef& r) -> lir::Referent {
            return lir::SharedStorageReferent{
                .symbol = StaticVariableSymbolOf(r.variable)};
          },
          [&](const mir::StaticPropertyRef& r) -> lir::Referent {
            return lir::SharedStorageReferent{
                .symbol = StaticPropertySymbolOf(r)};
          },
          // A body this unit defines is its function; a body of another
          // unit's namespace is reached by the symbol that unit emits it
          // under, as a call reaches it.
          [&](const mir::FunctionRef& f) -> lir::Referent {
            return lir::ReferentOf(
                ReferentOfCallable(f.callable, TranslateType(named)));
          },
          [&](const mir::ExternalObjectEntryRef& e) -> lir::Referent {
            return lir::ExternalFunctionReferent{
                .symbol = lir::ObjectEntrySymbol(
                    e.unit_name, e.body_name, ObjectSymbolPartOf(e.object)),
                .prototype = TranslateType(named)};
          },
          [&](const mir::DispatchEntryRef& e) -> lir::Referent {
            return lir::ReferentOf(EntryBody(e.method, TranslateType(named)));
          },
          [&](const mir::MethodRef& m) -> lir::Referent {
            return lir::ExternalFunctionReferent{
                .symbol = MethodSymbolOf(m), .prototype = TranslateType(named)};
          },
          [&](const mir::NamedStaticPropertyRef& r) -> lir::Referent {
            return lir::SharedStorageReferent{
                .symbol = lir::StaticPropertySymbol(
                    ClassQualifier(mir_->GetClass(r.of)), ClassPart(r.of),
                    lir::SymbolPartOf(&r.name, 0))};
          },
          [&](const mir::BringUpRef& r) -> lir::Referent {
            return lir::ExternalFunctionReferent{
                .symbol = BringUpEntrySymbol(r.unit_name, r.entry),
                .prototype = TranslateType(named)};
          },
          [&](const mir::CreationRef& c) -> lir::Referent {
            return lir::CreationReferent{.cls = LirClass(c.of)};
          },
          [&](const mir::DestructorRef& d) -> lir::Referent {
            return lir::DestructorReferent{.cls = LirClass(d.of)};
          },
          [&](const mir::DispatchTableRef& t) -> lir::Referent {
            return lir::DispatchTableReferent{.cls = LirClass(t.of)};
          },
          [&](const mir::InterfaceTableRef& t) -> lir::Referent {
            return lir::InterfaceTableReferent{
                .cls = LirClass(t.of), .iface = LirClass(t.iface)};
          }},
      target);
}

auto UnitLowerer::LirClass(mir::ClassId cls) -> lir::ClassId {
  if (const auto known = class_identities_.find(cls);
      known != class_identities_.end()) {
    return known->second;
  }
  const mir::Class& declared = mir_->GetClass(cls);
  if (!declared.defining_unit.has_value()) {
    throw InternalError(
        "mir_to_lir: a class of this unit is named before the unit's own "
        "classes are declared -- please report this as a bug");
  }
  const lir::ClassId id = out_.classes.Add(
      lir::Class{
          .defining_unit = declared.defining_unit,
          .states_every_member = false,
          .identity = declared.identity,
          .linkage = mir::LinkageOf(*mir_, cls),
          .base = std::nullopt,
          .members = {},
          .dispatch = {},
          .interface_tables = {}});
  class_identities_.emplace(cls, id);
  return id;
}

void UnitLowerer::StateMembers(mir::ClassId cls, std::size_t count) {
  const mir::Class& declared = mir_->GetClass(cls);
  if (!declared.defining_unit.has_value()) return;
  const lir::ClassId id = LirClass(cls);
  // A member is placed after the whole of what its class extends.
  if (!out_.classes.Get(id).base.has_value() && declared.base.has_value()) {
    const lir::TypeId base = ExtendedType(*declared.base);
    out_.classes.GetMutable(id).base = base;
  }
  for (std::size_t at = out_.classes.Get(id).members.size(); at < count; ++at) {
    const mir::FieldId field{static_cast<std::uint32_t>(at)};
    const lir::TypeId type = TranslateType(declared.fields.Get(field).type);
    out_.classes.GetMutable(id).members.push_back(lir::Member{.type = type});
  }
}

void UnitLowerer::StateEveryMember(mir::ClassId cls) {
  const mir::Class& declared = mir_->GetClass(cls);
  if (!declared.defining_unit.has_value()) return;
  StateMembers(cls, declared.fields.size());
  out_.classes.GetMutable(LirClass(cls)).states_every_member = true;
}

auto UnitLowerer::MemberRef(const mir::ClassFieldTarget& member)
    -> lir::StatedMemberRef {
  StateMembers(member.owner, std::size_t{member.slot.value} + 1);
  return lir::StatedMemberRef{
      .declared_by = ClassValueType(member.owner),
      .slot = lir::MemberSlot{member.slot.value}};
}

auto UnitLowerer::DispatchedRef(const mir::VirtualSlot& slot)
    -> lir::StatedDispatchRef {
  const mir::ClassId introducer =
      mir::DeclaringClassOf(*mir_, slot.introduced_by);
  const mir::Class& declared = mir_->GetClass(introducer);
  if (declared.defining_unit.has_value()) {
    const lir::ClassId id = LirClass(introducer);
    const auto found = std::ranges::find(
        declared.dispatch, slot, &mir::DispatchedBehavior::behavior);
    if (found == declared.dispatch.end()) {
      throw InternalError(
          "mir_to_lir: a dispatch names a behavior its introducer does not "
          "list -- please report this as a bug");
    }
    const auto count = static_cast<std::size_t>(
        std::distance(declared.dispatch.begin(), found) + 1);
    for (std::size_t at = out_.classes.Get(id).dispatch.size(); at < count;
         ++at) {
      const lir::StatedDispatchRef behavior =
          SlotRef(declared.dispatch[at].behavior);
      out_.classes.GetMutable(id).dispatch.push_back(
          lir::DispatchedBehavior{
              .behavior = behavior, .answered_by = std::nullopt});
    }
  }
  return SlotRef(slot);
}

auto UnitLowerer::SlotRef(const mir::VirtualSlot& slot)
    -> lir::StatedDispatchRef {
  const std::optional<lir::DispatchOrdinal>& ordinal =
      ordinals_.Get(slot.introduced_by);
  // A dispatch names the callable that introduced the behavior, which is the
  // one identity every class answering it agrees on, so a callable naming no
  // introduction is a producer that built the slot identity wrongly.
  if (!ordinal.has_value()) {
    throw InternalError(
        "mir_to_lir: a dispatch names a callable that introduces no behavior");
  }
  return lir::StatedDispatchRef{
      .introduced_by =
          ClassValueType(mir::DeclaringClassOf(*mir_, slot.introduced_by)),
      .ordinal = *ordinal};
}

auto UnitLowerer::TableBodyPrototype() const -> lir::TypeId {
  return out_.types.Intern(
      lir::Type{lir::MachineFunctionType{
          .params = {},
          .result = out_.types.Intern(lir::Type{lir::VoidType{}})}});
}

auto UnitLowerer::LowerDispatch(const mir::Class& cls)
    -> std::vector<lir::DispatchedBehavior> {
  const lir::TypeId erased = TableBodyPrototype();
  std::vector<lir::DispatchedBehavior> dispatch;
  dispatch.reserve(cls.dispatch.size());
  for (const mir::DispatchedBehavior& dispatched : cls.dispatch) {
    dispatch.push_back(
        lir::DispatchedBehavior{
            .behavior = SlotRef(dispatched.behavior),
            .answered_by =
                dispatched.answered_by.transform([&](mir::CallableId body) {
                  return EntryBody(body, erased);
                })});
  }
  return dispatch;
}

auto UnitLowerer::LowerInterfaceTables(const mir::Class& cls)
    -> std::vector<lir::InterfaceTable> {
  const lir::TypeId erased = TableBodyPrototype();
  std::vector<lir::InterfaceTable> tables;
  tables.reserve(cls.interface_tables.size());
  for (const mir::InterfaceTable& implemented : cls.interface_tables) {
    lir::InterfaceTable table{
        .of = ClassValueType(implemented.of), .answered_by = {}};
    for (const std::optional<mir::CallableId>& body : implemented.answered_by) {
      table.answered_by.push_back(body.transform([&](mir::CallableId answered) {
        return EntryBody(answered, erased);
      }));
    }
    tables.push_back(std::move(table));
  }
  return tables;
}

auto UnitLowerer::FunctionOf(mir::CallableId callable) const
    -> lir::FunctionId {
  const std::optional<lir::FunctionId>& fn = functions_.Get(callable);
  if (!fn.has_value()) {
    throw InternalError(
        std::format(
            "mir_to_lir: callable {} is no function of this unit, which "
            "defines no body for it -- please report this as a bug",
            callable.value));
  }
  return *fn;
}

auto UnitLowerer::EnteredAs(mir::CallableId callable) const -> CallableEntered {
  const mir::CallableDecl& decl = mir_->callables.Get(callable);
  return std::visit(
      Overloaded{
          // A callable this unit defines is its function, whoever declares it.
          [&](const mir::DefinedHere&) -> CallableEntered {
            return lir::FunctionTarget{.function = FunctionOf(callable)};
          },
          // A name in the DPI-C name space is reached as an external-linkage
          // symbol the execution session resolves (LRM 35.4); nothing about
          // the call names a unit or a class.
          [&](const mir::DefinedByForeignCode&) -> CallableEntered {
            return lir::ForeignTarget{
                .symbol = std::get<mir::DeclaredByNamespace>(decl.owner)
                              .foreign->foreign_name};
          },
          // Reached by the symbol the unit defining it emits it under.
          [&](const mir::DefinedByAnotherUnit&) -> CallableEntered {
            return lir::SymbolTarget{.symbol = CallableSymbolOf(callable)};
          },
          [&](const mir::LeftAbstract&) -> CallableEntered {
            throw InternalError(
                std::format(
                    "mir_to_lir: callable {}, which its class leaves to what "
                    "extends it, is entered other than by dispatch -- please "
                    "report this as a bug",
                    callable.value));
          }},
      mir::FormOf(decl));
}

auto UnitLowerer::CallableSymbolOf(mir::CallableId callable) const
    -> std::string {
  return std::visit(
      Overloaded{
          [&](const mir::DeclaredByClass&) {
            return ClassBodySymbolOf(callable);
          },
          [&](const mir::ConstructsClass& owner) {
            return ConstructorSymbolOf(owner.cls);
          },
          [&](const mir::DeclaredByNamespace&) {
            return NamespaceCallableSymbolOf(callable);
          },
          [&](const mir::DeclaredByRecord&) {
            return RecordMethodSymbolOf(callable);
          },
          [&](const mir::DeclaredByClosure& owner) {
            return lir::ClosureInvokeSymbol(
                out_.body_name, owner.closure.value);
          }},
      mir_->OwnerOf(callable));
}

auto UnitLowerer::ReferentOfCallable(
    mir::CallableId callable, lir::TypeId prototype) const -> lir::TableBody {
  return std::visit(
      Overloaded{
          [](const lir::FunctionTarget& target) -> lir::TableBody {
            return lir::FunctionReferent{.function = target.function};
          },
          [&](lir::SymbolTarget target) -> lir::TableBody {
            return lir::ExternalFunctionReferent{
                .symbol = std::move(target.symbol), .prototype = prototype};
          },
          [&](const lir::ForeignTarget&) -> lir::TableBody {
            throw InternalError(
                std::format(
                    "mir_to_lir: the address of callable {}, a function the "
                    "foreign program defines, is taken -- please report this "
                    "as a bug",
                    callable.value));
          }},
      EnteredAs(callable));
}

auto UnitLowerer::CallTargetOf(mir::CallableId callable) const
    -> lir::CallTarget {
  return std::visit(
      Overloaded{
          [](lir::FunctionTarget target) { return lir::CallTarget{target}; },
          [](lir::SymbolTarget target) {
            return lir::CallTarget{std::move(target)};
          },
          [](lir::ForeignTarget target) {
            return lir::CallTarget{std::move(target)};
          }},
      EnteredAs(callable));
}

auto UnitLowerer::ConstructorSymbolOf(mir::ClassId cls) const -> std::string {
  return lir::ConstructorSymbol(
      ClassQualifier(mir_->GetClass(cls)), ClassPart(cls));
}

auto UnitLowerer::MethodSymbolOf(const mir::MethodRef& method) const
    -> std::string {
  if (!method.name.has_value()) {
    return ConstructorSymbolOf(method.of);
  }
  return lir::ClassCallableSymbol(
      ClassQualifier(mir_->GetClass(method.of)), ClassPart(method.of),
      lir::SymbolPart::Name(*method.name));
}

auto UnitLowerer::RecordMethodSymbolOf(mir::CallableId method) const
    -> std::string {
  const auto* owner =
      std::get_if<mir::DeclaredByRecord>(&mir_->OwnerOf(method));
  if (owner == nullptr) {
    throw InternalError(
        std::format(
            "mir_to_lir: callable {} is named as a method of a record, which "
            "no record declares -- please report this as a bug",
            method.value));
  }
  const mir::TypeDeclarationRef declaration =
      mir::RecordDeclarationOf(*mir_, owner->record);
  return lir::RecordMethodSymbol(
      declaration.unit_name, declaration.path, owner->answers);
}

auto UnitLowerer::ConstructionCallTargetOf(mir::ClassId cls) const
    -> lir::CallTarget {
  const std::optional<mir::CallableId>& constructor =
      mir_->CallablesOf(cls).constructor;
  if (!constructor.has_value()) {
    throw InternalError(
        "mir_to_lir: a construction enters a class no object is built of -- "
        "please report this as a bug");
  }
  return CallTargetOf(*constructor);
}

auto UnitLowerer::ClosureDeclaration(mir::ClosureId closure) const
    -> lir::ClosureId {
  return closure_identities_.Get(closure);
}

auto UnitLowerer::RecordDeclaration(mir::RecordId record) -> lir::RecordId {
  if (const auto known = record_identities_.find(record);
      known != record_identities_.end()) {
    return known->second;
  }
  const mir::RecordDecl& decl = mir_->GetRecord(record);
  if (!decl.defining_unit.has_value() ||
      !std::holds_alternative<mir::LanguageLayout>(decl.layout)) {
    throw InternalError(
        "RecordDeclaration: no record declaration stands behind a structure C "
        "code reads, which is machine data, and a record of this unit is "
        "declared before it is named -- please report this as a bug");
  }
  const lir::RecordId id = out_.records.Declare();
  record_identities_.emplace(record, id);
  out_.records.Define(id, LowerRecord(record));
  return id;
}

auto UnitLowerer::LowerRecord(mir::RecordId id) -> lir::RecordDecl {
  const mir::RecordDecl& decl = mir_->GetRecord(id);
  lir::RecordDecl lowered{
      .defining_unit = decl.defining_unit,
      .path = decl.path,
      .linkage = mir::LinkageOf(*mir_, id),
      .kind = TranslateRecordKind(mir::KindOf(decl)),
      .elements = TranslateTypes(mir::ComponentsOf(decl)),
      .methods = {}};
  // A method of a record another unit declares is that unit's function.
  if (!decl.defining_unit.has_value()) {
    for (const mir::CallableId method : mir_->RecordMethodsOf(id)) {
      lowered.methods.push_back(
          lir::RecordMethod{
              .answers = mir::AnsweredOperationOf(*mir_, method),
              .function = FunctionOf(method)});
    }
  }
  return lowered;
}

auto UnitLowerer::TypeOperationFunction(const mir::TypeOperationTarget& target)
    -> lir::FunctionId {
  lir::TypeOperation operation{
      .type = TranslateType(target.type), .answers = target.answers};
  for (const mir::TypeId argument : target.arguments) {
    operation.arguments.push_back(TranslateType(argument));
  }
  return GetOrDeclareFunction(operation, target);
}

auto UnitLowerer::TypeOperationFunction(
    lir::TypeId type, support::ValueOperation answers) -> lir::FunctionId {
  return GetOrDeclareFunction(
      lir::TypeOperation{.type = type, .answers = answers},
      ResolveTarget(type, answers));
}

auto UnitLowerer::GetOrDeclareFunction(
    const lir::TypeOperation& operation, const mir::TypeOperationTarget& target)
    -> lir::FunctionId {
  const auto found = out_.type_operations.find(operation);
  if (found != out_.type_operations.end()) {
    if (!found->second.has_value()) {
      RefuseOperationNotGiven(operation.answers);
    }
    return *found->second;
  }
  const lir::FunctionId function =
      DeclareTypeOperationFunction(operation, target);
  AddPending(operation, target);
  return function;
}

auto UnitLowerer::MachineBoolType() -> lir::TypeId {
  return TranslateType(mir_->builtins.machine_bool);
}

auto UnitLowerer::ClosureValueType(mir::ClosureId closure) -> lir::TypeId {
  return out_.types.Intern(
      lir::Type{lir::ClosureType{.closure_id = ClosureDeclaration(closure)}});
}

auto UnitLowerer::ClassValueType(mir::ClassId cls) -> lir::TypeId {
  return out_.types.Intern(
      lir::Type{lir::ObjectType{.class_id = LirClass(cls)}});
}

}  // namespace lyra::lowering::mir_to_lir
